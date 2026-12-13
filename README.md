# ARA 363 — Estatística bayesiana em COBOL

![logo](assets/logo.svg)

![demo](assets/demo.gif)

> **"Crenças que aprendem."**

Agente especializado em estatística bayesiana, da família ARA (de
allyxzs), escrito em **COBOL** (GnuCOBOL, formato livre). Antes dos
dados, uma crença — o *prior*. Depois dos dados, a crença revisada —
o *posterior*, proporcional a prior vezes verossimilhança. O núcleo
matemático é 100% COBOL, com funções especiais próprias: log-gama de
Lanczos, beta e gama incompletas por série e fração contínua, e
quantis por bisseção sobre a CDF. Python aparece só no despachante
web (COBOL não tem sockets) e no gerador de GIF/PNG.

![print](assets/print.png)

![gráfico](assets/grafico.svg)

## O que ele calcula

| caso | resultado | como |
|---|---|---|
| teste médico (sens. 0,99, espec. 0,95, prevalência 0,01) | VPP = 0,166667; VPN = 0,999894 | Bayes discreto |
| Monty Hall | ficar = 1/3, trocar = 2/3 | Bayes discreto |
| moeda, prior Beta(2,2), 7 caras/3 coroas | posterior Beta(9,5), média 0,642857, IC 95% [0,385738; 0,861421] | Beta-Binomial |
| alturas, prior N(170, 10²), n=25, x̄=176, σ=5 | posterior N(175,9406; 0,9950²) | Normal-Normal |
| chegadas, prior Gama(2, taxa 1), 12 em 3 períodos | posterior Gama(14, taxa 4), média 3,5, preditiva P(Y=0)=0,043980 | Gama-Poisson |
| 3 categorias, prior (1,1,1), contagens (10,5,5) | preditiva (0,478261; 0,260870; 0,260870) | Dirichlet-Multinomial |
| moeda 7/3 vs justa | BF₁₀ = 0,775758 (evidência fraca) | fator de Bayes |
| moeda 9/1 vs justa | BF₁₀ = 9,309091 | fator de Bayes |
| posterior Beta(9,5) por MCMC | média amostral 0,632065 (analítica 0,642857) | Metropolis-Hastings, semente fixa |

Também: prior de Jeffreys Beta(½,½) vs uniforme, regra de Laplace
como caso do Dirichlet, atualização sequencial igual à em lote
(verificado nos testes), preditivas e intervalos de credibilidade.

## Como rodar

Requer o GnuCOBOL (`cobc`):

```sh
sudo apt-get install -y gnucobol
./bin/ara363 --version   # ARA 363 1.0.0
./bin/ara363 demo
```

O lançador procura o `cobc` em `$COBC`, `~/gnucobol` ou no `PATH` e
compila `src/ara363.cob` para `build/ara363` na primeira execução
(ou quando o fonte muda).

Comandos:

```sh
./bin/ara363 medico 0.99 0.95 0.01   # VPP/VPN do teste médico
./bin/ara363 beta 2 2 7 3            # Beta-Binomial
./bin/ara363 normal 170 10 5 25 176  # Normal-Normal
./bin/ara363 gama 2 1 12 3           # Gama-Poisson
./bin/ara363 dirichlet               # Dirichlet-Multinomial
./bin/ara363 fator 9 1               # fator de Bayes da moeda
./bin/ara363 monty                   # Monty Hall bayesiano
./bin/ara363 mcmc                    # Metropolis-Hastings
./bin/ara363 serve                   # web em http://127.0.0.1:3630/
```

Saída real de `./bin/ara363 beta 2 2 7 3`:

```text
Beta-Binomial: posterior Beta(9.00, 5.00)
  média = 0.642857  moda = 0.666667
  IC 95% = [0.385738, 0.861421]
  preditiva P(próximo sucesso) = média
```

## Interface web

`./bin/ara363 serve [--port 3630]` sobe a página só em
`127.0.0.1:3630`: uma pasta de escritório anos 60 — papel manila,
aba, campos pontilhados datilografados, clipe de papel e carimbo
azul **ARQUIVADO**. Os formulários consultam a API local, calculada
na hora pelo núcleo COBOL:

- `GET /api/beta?a=2&b=2&s=7&f=3`
- `GET /api/medico?sens=0.99&espec=0.95&prev=0.01`
- `GET /api/fator?caras=9&coroas=1`
- `GET /api/normal?mu0=170&tau=10&sigma=5&n=25&xbar=176`
- `GET /api/grafico.svg` — prior × verossimilhança × posterior,
  gerado pelo próprio COBOL

Parâmetro fora do intervalo responde 400, rota desconhecida 404 e
método diferente de GET 405.

## Testes

```sh
make test
```

São 73 verificações numéricas dentro do próprio COBOL
(`./bin/ara363 test`: âncoras de log-gama, beta/gama incompletas,
quantis, conjugados, fator de Bayes, MCMC determinístico contra o
valor analítico) e 8 verificações de integração em
`tests/testes.sh` (versão, API, gráfico byte a byte, página). O CI
(GitHub Actions, ubuntu-24.04) instala o GnuCOBOL, roda os testes, a
demo e confere que `assets/grafico.svg` é byte a byte a saída do
gerador (`make grafico` + `git diff`).

## Estrutura

```text
bin/ara363            lançador (acha o cobc, compila, executa)
src/ara363.cob        núcleo COBOL: matemática, CLI, demo, página,
                      gráfico SVG e testes internos
src/web.py            despachante web (só 127.0.0.1)
tests/testes.sh       verificações de integração
tools/make_gifs.py    gera demo.gif/print.png da saída real (PIL)
assets/               logo.svg, grafico.svg, demo.gif, print.png
Makefile              build / test / demo / grafico / serve / clean
```

## Ressalvas honestas

- As contas usam `COMP-2` (double). As intrínsecas do GnuCOBOL
  (`FUNCTION LOG`, `EXP` etc.) são lentas nesta versão, então o MCMC
  usa 6.000 iterações (burn-in de 1.000) e a demo leva alguns
  segundos; a média amostral fica a ~0,011 da analítica, dentro da
  tolerância declarada nos testes (0,02).
- O quantil normal por bisseção sobre a CDF (via gama incompleta)
  tem precisão de ~2×10⁻⁶, declarada na tolerância do teste.
- O Dirichlet-Multinomial da CLI é o exemplo fixo (1,1,1)/(10,5,5);
  a API cobre Beta-Binomial, teste médico, fator de Bayes e
  Normal-Normal.
- A página e o gráfico são gerados pelo COBOL; o servidor Python só
  valida parâmetros e entrega as respostas, porque COBOL não tem
  sockets.

## Licença

MIT — veja [LICENSE](LICENSE).
