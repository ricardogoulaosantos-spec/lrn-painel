# Painel LRN (Shiny) · versão de demonstração

Painel do mercado de trabalho formal construído a partir da Lista de Relação Nominal (LRN).
**Abrir o painel:** <https://ricardogoulaosantos-spec.github.io/lrn-painel/>
(endereço curto, que reencaminha para a app em <https://01a26988-14bd-0dc3-3419-3255e97c6be7.share.connect.posit.cloud>)

**Dados fictícios:** painel simulado 2015–2025, escala 1:20. Serve apenas para demonstração.

## Conteúdo deste repositório
| Ficheiro | Função |
|---|---|
| `app.R` | A app Shiny. Lê apenas `agregados.rds`. |
| `agregados.rds` | Só agregados, já com as regras de confidencialidade aplicadas (mín. 10 registos e 3 empregadores por célula; nenhum empregador com mais de 50% da célula). As células suprimidas aparecem como **x**. |
| `manifest.json` | Lista das dependências R, usada pelo Posit Connect Cloud (R 4.3.3, shiny 1.8.0, bslib 0.6.1, data.table 1.14.10, ggplot2 3.4.4, DT 0.31). |

**Não adicionar** microdados a este repositório (CSV/XLSX de trabalhadores, estabelecimentos ou empregadores, nem `preparar_dados.R` com caminhos para eles). No plano gratuito o repositório tem de ser público.

## Publicar no Posit Connect Cloud
1. Crie um repositório **público** no GitHub (ex.: `lrn-painel`) e carregue estes 4 ficheiros na raiz.
2. Entre em <https://connect.posit.cloud> com a conta GitHub.
3. Clique em **Publish** → **Shiny**. Na primeira vez, instale a GitHub App do Posit e dê-lhe acesso ao repositório.
4. Escolha o repositório, o ramo `main` e o ficheiro principal `app.R`.
5. Deixe ligado **Automatically publish on push** e clique em **Publish**.
6. Copie o endereço público (`https://<id>.share.connect.posit.cloud`) para usar nas apresentações.

## Endereço curto e código QR
A pasta `docs/` é publicada pelo GitHub Pages e só contém uma página que reencaminha para a app.
Os códigos QR para slides e cartazes estão em `docs/qr/` (PNG e SVG).

## Antes de cada demonstração
- Abra o endereço **5–10 minutos antes**. Em planos gratuitos a app adormece quando não é usada e o primeiro arranque pode levar um minuto.
- Tenha como reserva a versão estática (`painel/index.html` + `data.json`), que abre sem servidor, mesmo localmente.

## Actualizar os dados
Volte a gerar `agregados.rds` com `preparar_dados.R` (na pasta `painel_shiny` do projecto, fora deste repositório) e substitua o ficheiro aqui. Se mudar as versões dos pacotes, regenere o manifesto:
```r
rsconnect::writeManifest(appDir = ".", appFiles = c("app.R", "agregados.rds"))
```
