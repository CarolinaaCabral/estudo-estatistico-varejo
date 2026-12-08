# 📊 Estudo estatístico do varejo

Estudo de caso da disciplina de **Estatística II** do curso de **Engenharia de Software** da **Universidade de Pernambuco (UPE), Campus Garanhuns**.

**Alunos** — Maria Carolina Cabral e Gustavo Vilela

O projeto usa R para analisar dados da rede fictícia de supermercados **Serra Verde**. O estudo compara as lojas Centro e Heliópolis, avalia duas abordagens de convite ao programa de fidelidade e investiga a relação entre o preço promocional do frango e a quantidade vendida.

## 📈 Etapas da análise

| Etapa | Pergunta investigada | Métodos |
| --- | --- | --- |
| 1. Gasto por compra | O gasto médio por compra é maior na loja Centro? | Estatísticas descritivas, teste Z com desvios populacionais conhecidos, teste F para comparar variâncias e teste t para amostras independentes. |
| 2. Tempo de espera | As lojas diferem no tempo médio de espera no caixa? | Estatísticas descritivas, boxplots, teste F e teste t de Welch com comparação dos valores críticos para os graus de liberdade exatos e truncados. |
| 3. Cesta básica | O preço médio dos mesmos produtos difere entre as lojas? | Diferenças de preço por produto e teste t para amostras pareadas. |
| 4. Programa de fidelidade | O convite verbal gera maior adesão que o folheto? | Comparação de duas proporções em um teste A/B unilateral, sem correção de continuidade. |
| 5. Venda de frango | Como o preço promocional se relaciona com a quantidade vendida? | Diagrama de dispersão, correlação de Pearson, regressão linear simples, ANOVA, testes t dos coeficientes e análise de resíduos. |

Os testes usam nível de significância de **5%**. As saídas apresentam as hipóteses, a estatística observada, os valores críticos, o valor-p e a decisão de cada teste solicitado.

## 📁 Arquivos do projeto

| Caminho | Conteúdo |
| --- | --- |
| `resultados/` | Pasta criada na execução com as saídas numéricas e os três gráficos. |
| [`analise_estudo_caso.R`](analise_estudo_caso.R) | Script comentado que carrega os dados, executa as cinco etapas e gera as saídas. |
| [`dados_estudo_caso.R`](dados_estudo_caso.R) | Base de dados fornecida para a atividade, organizada em vetores e tabelas do R. |
| [`Relatorio_estatistica.pdf`](Relatorio_estatistica.pdf) | Relatório final com as tabelas, os gráficos e a interpretação dos resultados. |


## ▶️ Como executar

### 💻 No VS Code ou em outro terminal

1. Instale o [R](https://cran.r-project.org/). No VS Code, abra a pasta do projeto em **Arquivo → Abrir Pasta**. Os dois arquivos `.R` devem ficar na raiz dessa pasta.
2. Abra o terminal na raiz do projeto e confirme que o R está disponível.

   ```powershell
   Rscript --version
   ```

3. Instale o pacote **BSDA**, usado no teste Z da primeira etapa. Faça isso uma vez no ambiente R que vai executar o script.

   ```powershell
   Rscript -e "install.packages('BSDA', repos='https://cloud.r-project.org')"
   ```

4. Rode o script principal. Ele carrega o arquivo de dados automaticamente.

   ```powershell
   Rscript analise_estudo_caso.R
   ```

Se o PowerShell informar que `Rscript` não é reconhecido, adicione ao **Path** do usuário a pasta que contém `Rscript.exe` e reabra o VS Code. Para testar sem alterar o Path, use o caminho completo para o executável, ajustando a versão conforme sua instalação.

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" --version
```

Você pode usar o mesmo caminho no lugar de `Rscript` nos comandos dos passos 3 e 4.

### 🖥️ No RStudio

Abra `analise_estudo_caso.R` e defina a pasta do projeto como diretório de trabalho em **Session → Set Working Directory → To Source File Location**. Use o Console para instalar o pacote, se necessário, e executar a análise.

```r
install.packages("BSDA", repos = "https://cloud.r-project.org")
source("analise_estudo_caso.R", encoding = "UTF-8")
```

Se o script informar que o arquivo de dados está faltando, use `getwd()` no Console para verificar se o diretório atual contém os dois arquivos `.R`.