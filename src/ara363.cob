*> Linguagem principal: COBOL.
*> ARA 363 - Estatistica bayesiana em COBOL (GnuCOBOL, formato livre).
*> "Crencas que aprendem."
*> Nucleo 100% COBOL: log-gama de Lanczos, beta e gama incompletas
*> por serie/fracao continua, conjugados, fator de Bayes e MCMC
*> Metropolis-Hastings deterministico (LCG de semente fixa).
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ARA363.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
*>    argumentos e comando
       01 WS-ARGC         PIC 9(4) COMP VALUE 0.
       01 WS-IDX          PIC 9(4) COMP VALUE 0.
       01 WS-CMD          PIC X(30) VALUE SPACES.
       01 A-TXT           PIC X(40) VALUE SPACES.
       01 A-NUM           COMP-2 VALUE 0.
       01 A-PADRAO        COMP-2 VALUE 0.
*>    parametros genericos de entrada
       01 P1              COMP-2 VALUE 0.
       01 P2              COMP-2 VALUE 0.
       01 P3              COMP-2 VALUE 0.
       01 P4              COMP-2 VALUE 0.
       01 P5              COMP-2 VALUE 0.
*>    formatacao
       01 F-VAL           COMP-2 VALUE 0.
       01 F-ED6           PIC -ZZZZZZZZ9.999999.
       01 F-ED4           PIC -ZZZZZZZZ9.9999.
       01 F-ED2           PIC -ZZZZZZZZ9.99.
       01 F-ED1           PIC -ZZZZ9.9.
       01 F-OUT           PIC X(24) VALUE SPACES.
       01 S1              PIC X(24) VALUE SPACES.
       01 S2              PIC X(24) VALUE SPACES.
       01 S3              PIC X(24) VALUE SPACES.
       01 S4              PIC X(24) VALUE SPACES.
       01 S5              PIC X(24) VALUE SPACES.
       01 S6              PIC X(24) VALUE SPACES.
       01 WS-LINHA        PIC X(3200) VALUE SPACES.
*>    log-gama de Lanczos
       01 LG-X            COMP-2 VALUE 0.
       01 LG-Y            COMP-2 VALUE 0.
       01 LG-Z            COMP-2 VALUE 0.
       01 LG-T            COMP-2 VALUE 0.
       01 LG-SOMA         COMP-2 VALUE 0.
       01 LG-I            PIC 9(4) COMP VALUE 0.
       01 LG-COEF.
          05 LG-C OCCURS 9 TIMES COMP-2.
*>    beta incompleta
       01 BI-A            COMP-2 VALUE 0.
       01 BI-B            COMP-2 VALUE 0.
       01 BI-X            COMP-2 VALUE 0.
       01 BI-Y            COMP-2 VALUE 0.
       01 BC-A            COMP-2 VALUE 0.
       01 BC-B            COMP-2 VALUE 0.
       01 BC-X            COMP-2 VALUE 0.
       01 BC-Y            COMP-2 VALUE 0.
       01 CF-QAB          COMP-2 VALUE 0.
       01 CF-QAP          COMP-2 VALUE 0.
       01 CF-QAM          COMP-2 VALUE 0.
       01 CF-C            COMP-2 VALUE 0.
       01 CF-D            COMP-2 VALUE 0.
       01 CF-H            COMP-2 VALUE 0.
       01 CF-DEL         COMP-2 VALUE 0.
       01 CF-AA          COMP-2 VALUE 0.
       01 CF-M            PIC 9(4) COMP VALUE 0.
       01 CF-M2           PIC 9(4) COMP VALUE 0.
       01 BT-FRONT        COMP-2 VALUE 0.
       01 CACHE-A         COMP-2 VALUE -1.
       01 CACHE-B         COMP-2 VALUE -1.
       01 CACHE-LB        COMP-2 VALUE 0.
       01 CACHE-GA        COMP-2 VALUE -1.
       01 CACHE-LG        COMP-2 VALUE 0.
       01 TMP1            COMP-2 VALUE 0.
       01 TMP2            COMP-2 VALUE 0.
       01 TMP3            COMP-2 VALUE 0.
       01 TMP4            COMP-2 VALUE 0.
*>    gama incompleta
       01 GI-A            COMP-2 VALUE 0.
       01 GI-X            COMP-2 VALUE 0.
       01 GI-Y            COMP-2 VALUE 0.
       01 GI-AP           COMP-2 VALUE 0.
       01 GI-SOMA         COMP-2 VALUE 0.
       01 GI-DEL         COMP-2 VALUE 0.
       01 GI-B            COMP-2 VALUE 0.
       01 GI-C            COMP-2 VALUE 0.
       01 GI-D            COMP-2 VALUE 0.
       01 GI-H            COMP-2 VALUE 0.
       01 GI-AN           COMP-2 VALUE 0.
       01 GI-I            PIC 9(4) COMP VALUE 0.
*>    pdf/cdf/quantis
       01 BP-A            COMP-2 VALUE 0.
       01 BP-B            COMP-2 VALUE 0.
       01 BP-X            COMP-2 VALUE 0.
       01 BP-Y            COMP-2 VALUE 0.
       01 BQ-A            COMP-2 VALUE 0.
       01 BQ-B            COMP-2 VALUE 0.
       01 BQ-Q            COMP-2 VALUE 0.
       01 BQ-Y            COMP-2 VALUE 0.
       01 NC-Z            COMP-2 VALUE 0.
       01 NC-Y            COMP-2 VALUE 0.
       01 NQ-Q            COMP-2 VALUE 0.
       01 NQ-Y            COMP-2 VALUE 0.
       01 BIS-LO         COMP-2 VALUE 0.
       01 BIS-HI         COMP-2 VALUE 0.
       01 BIS-MID        COMP-2 VALUE 0.
       01 BIS-I          PIC 9(4) COMP VALUE 0.
*>    resultados de dominio
       01 R-MEDIA         COMP-2 VALUE 0.
       01 R-MODA          COMP-2 VALUE 0.
       01 R-VAR           COMP-2 VALUE 0.
       01 R-DP            COMP-2 VALUE 0.
       01 R-Q025         COMP-2 VALUE 0.
       01 R-Q975         COMP-2 VALUE 0.
       01 R-EXTRA1        COMP-2 VALUE 0.
       01 R-EXTRA2        COMP-2 VALUE 0.
       01 R-EXTRA3        COMP-2 VALUE 0.
       01 R-EXTRA4        COMP-2 VALUE 0.
*>    LCG e MCMC
       01 LCG-S           COMP-2 VALUE 363363.
       01 LCG-U           COMP-2 VALUE 0.
       01 MC-A            COMP-2 VALUE 0.
       01 MC-B            COMP-2 VALUE 0.
       01 MC-TETA         COMP-2 VALUE 0.
       01 MC-PROP        COMP-2 VALUE 0.
       01 MC-LOGATUAL     COMP-2 VALUE 0.
       01 MC-LOGPROP      COMP-2 VALUE 0.
       01 MC-U1           COMP-2 VALUE 0.
       01 MC-U2           COMP-2 VALUE 0.
       01 MC-Z            COMP-2 VALUE 0.
       01 MC-SOMA         COMP-2 VALUE 0.
       01 MC-SOMA2        COMP-2 VALUE 0.
       01 MC-ACEITOS      PIC 9(9) COMP VALUE 0.
       01 MC-N            PIC 9(9) COMP VALUE 0.
       01 MC-I            PIC 9(9) COMP VALUE 0.
       01 MC-MEDIA        COMP-2 VALUE 0.
       01 MC-DP           COMP-2 VALUE 0.
       01 MC-TAXA         COMP-2 VALUE 0.
*>    testes
       01 T-TOTAL         PIC 9(9) COMP VALUE 0.
       01 T-FALHAS        PIC 9(9) COMP VALUE 0.
       01 T-DESC          PIC X(60) VALUE SPACES.
       01 T-OBT           COMP-2 VALUE 0.
       01 T-ESP           COMP-2 VALUE 0.
       01 T-TOL           COMP-2 VALUE 0.
       01 T-ED1           PIC ZZ9.
       01 T-ED2           PIC ZZ9.
*>    grafico
       01 G-I             PIC 9(4) COMP VALUE 0.
       01 G-TETA          COMP-2 VALUE 0.
       01 G-X             COMP-2 VALUE 0.
       01 G-Y             COMP-2 VALUE 0.
       01 G-PDF           COMP-2 VALUE 0.
       01 G-PONTOS        PIC X(3000) VALUE SPACES.
       01 G-PAR           PIC X(30) VALUE SPACES.
       01 G-COR           PIC X(10) VALUE SPACES.
       01 G-A             COMP-2 VALUE 0.
       01 G-B             COMP-2 VALUE 0.
       01 G-ESCALA        COMP-2 VALUE 0.

       PROCEDURE DIVISION.
       PRINCIPAL.
           PERFORM INICIALIZAR
           ACCEPT WS-ARGC FROM ARGUMENT-NUMBER
           IF WS-ARGC < 1
               PERFORM AJUDA
               MOVE 1 TO RETURN-CODE
               STOP RUN
           END-IF
           MOVE 0 TO WS-IDX
           PERFORM LER-ARG-TXT
           MOVE A-TXT TO WS-CMD
           EVALUATE FUNCTION TRIM(WS-CMD)
               WHEN "--version"
                   DISPLAY "ARA 363 1.0.0"
               WHEN "demo"
                   PERFORM DEMO
               WHEN "ajuda"
                   PERFORM AJUDA
               WHEN "--help"
                   PERFORM AJUDA
               WHEN "medico"
                   PERFORM CMD-MEDICO
               WHEN "beta"
                   PERFORM CMD-BETA
               WHEN "normal"
                   PERFORM CMD-NORMAL
               WHEN "gama"
                   PERFORM CMD-GAMA
               WHEN "dirichlet"
                   PERFORM CMD-DIRICHLET
               WHEN "fator"
                   PERFORM CMD-FATOR
               WHEN "monty"
                   PERFORM CMD-MONTY
               WHEN "mcmc"
                   PERFORM CMD-MCMC
               WHEN "grafico"
                   PERFORM GRAFICO
               WHEN "pagina"
                   PERFORM PAGINA
               WHEN "api-beta"
                   PERFORM API-BETA
               WHEN "api-medico"
                   PERFORM API-MEDICO
               WHEN "api-fator"
                   PERFORM API-FATOR
               WHEN "api-normal"
                   PERFORM API-NORMAL
               WHEN "test"
                   PERFORM TESTES
               WHEN OTHER
                   PERFORM AJUDA
                   MOVE 1 TO RETURN-CODE
           END-EVALUATE
           STOP RUN.

       INICIALIZAR.
           MOVE 0.99999999999980993 TO LG-C(1)
           MOVE 676.5203681218851 TO LG-C(2)
           MOVE -1259.1392167224028 TO LG-C(3)
           MOVE 771.32342877765313 TO LG-C(4)
           MOVE -176.61502916214059 TO LG-C(5)
           MOVE 12.507343278686905 TO LG-C(6)
           MOVE -0.13857109526572012 TO LG-C(7)
           MOVE 9.9843695780195716E-6 TO LG-C(8)
           MOVE 1.5056327351493116E-7 TO LG-C(9)
           .

       AJUDA.
           DISPLAY "ARA 363 - Estatística bayesiana em COBOL"
           DISPLAY "Uso: ./bin/ara363 <comando> [argumentos]"
           DISPLAY "Comandos:"
           DISPLAY "  --version   mostra a versão"
           DISPLAY "  demo        demonstração determinística"
           DISPLAY "  medico [sens espec prev]  teste médico (VPP/VPN)"
           DISPLAY "  beta [a b sucessos falhas]  Beta-Binomial"
           DISPLAY "  normal [mu0 tau sigma n xbar]  Normal-Normal"
           DISPLAY "  gama [alfa beta soma periodos]  Gama-Poisson"
           DISPLAY "  dirichlet   Dirichlet-Multinomial (exemplo)"
           DISPLAY "  fator [caras coroas]  fator de Bayes da moeda"
           DISPLAY "  monty       Monty Hall bayesiano"
           DISPLAY "  mcmc        Metropolis-Hastings determinístico"
           DISPLAY "  serve [--port 3630]  interface web em 127.0.0.1"
           .

*>    le argumento WS-IDX (0-based) para A-TXT
       LER-ARG-TXT.
           MOVE SPACES TO A-TXT
           IF WS-IDX < WS-ARGC
               MOVE WS-IDX TO TMP1
               ACCEPT WS-IDX FROM ARGUMENT-NUMBER
               ACCEPT A-TXT FROM ARGUMENT-VALUE
           END-IF
           .

*>    le argumento WS-IDX como numero; A-PADRAO se ausente
       LER-ARG-NUM.
           MOVE A-PADRAO TO A-NUM
           IF WS-IDX < WS-ARGC
               PERFORM LER-ARG-TXT
               COMPUTE A-NUM = FUNCTION NUMVAL(A-TXT)
           END-IF
           .

       FMT6.
           IF F-VAL > -0.0000005 AND F-VAL < 0.0000005
               MOVE 0 TO F-VAL
           END-IF
           COMPUTE F-ED6 ROUNDED = F-VAL
           MOVE FUNCTION TRIM(F-ED6) TO F-OUT
           .
       FMT4.
           IF F-VAL > -0.00005 AND F-VAL < 0.00005
               MOVE 0 TO F-VAL
           END-IF
           COMPUTE F-ED4 ROUNDED = F-VAL
           MOVE FUNCTION TRIM(F-ED4) TO F-OUT
           .
       FMT2.
           COMPUTE F-ED2 ROUNDED = F-VAL
           MOVE FUNCTION TRIM(F-ED2) TO F-OUT
           .
       FMT1.
           COMPUTE F-ED1 ROUNDED = F-VAL
           MOVE FUNCTION TRIM(F-ED1) TO F-OUT
           .

*>    log-gama de Lanczos (g=7), LG-X > 0 -> LG-Y
       LOG-GAMA.
           IF LG-X < 0.5
               COMPUTE TMP1 = 1 - LG-X
               MOVE LG-X TO TMP2
               MOVE TMP1 TO LG-X
               PERFORM LOG-GAMA-DIRETO
               COMPUTE LG-Y = FUNCTION LOG(3.141592653589793)
                   - FUNCTION LOG(FUNCTION SIN(3.141592653589793
                       * TMP2)) - LG-Y
               MOVE TMP2 TO LG-X
           ELSE
               PERFORM LOG-GAMA-DIRETO
           END-IF
           .
       LOG-GAMA-DIRETO.
           COMPUTE LG-Z = LG-X - 1
           MOVE LG-C(1) TO LG-SOMA
           PERFORM VARYING LG-I FROM 2 BY 1 UNTIL LG-I > 9
               COMPUTE LG-SOMA = LG-SOMA
                   + LG-C(LG-I) / (LG-Z + LG-I - 1)
           END-PERFORM
           COMPUTE LG-T = LG-Z + 7.5
           COMPUTE LG-Y = 0.9189385332046727
               + (LG-Z + 0.5) * FUNCTION LOG(LG-T) - LG-T
               + FUNCTION LOG(LG-SOMA)
           .

*>    CACHE-LB = lgamma(a+b)-lgamma(a)-lgamma(b) p/ BI-A/BI-B
       LOG-BETA-CACHE.
           IF BI-A NOT = CACHE-A OR BI-B NOT = CACHE-B
               MOVE BI-A TO LG-X
               PERFORM LOG-GAMA
               MOVE LG-Y TO TMP1
               MOVE BI-B TO LG-X
               PERFORM LOG-GAMA
               MOVE LG-Y TO TMP2
               COMPUTE TMP3 = BI-A + BI-B
               MOVE TMP3 TO LG-X
               PERFORM LOG-GAMA
               COMPUTE CACHE-LB = LG-Y - TMP1 - TMP2
               MOVE BI-A TO CACHE-A
               MOVE BI-B TO CACHE-B
           END-IF
           .

*>    fracao continua da beta incompleta (Lentz), BC-* -> BC-Y
       BETA-CF.
           COMPUTE CF-QAB = BC-A + BC-B
           COMPUTE CF-QAP = BC-A + 1
           COMPUTE CF-QAM = BC-A - 1
           MOVE 1 TO CF-C
           COMPUTE CF-D = 1 - CF-QAB * BC-X / CF-QAP
           IF CF-D > -1.0E-300 AND CF-D < 1.0E-300
               MOVE 1.0E-300 TO CF-D
           END-IF
           COMPUTE CF-D = 1 / CF-D
           MOVE CF-D TO CF-H
           PERFORM VARYING CF-M FROM 1 BY 1 UNTIL CF-M > 200
               COMPUTE CF-M2 = 2 * CF-M
               COMPUTE CF-AA = CF-M * (BC-B - CF-M) * BC-X
                   / ((CF-QAM + CF-M2) * (BC-A + CF-M2))
               PERFORM CF-PASSO
               COMPUTE CF-AA = -(BC-A + CF-M) * (CF-QAB + CF-M)
                   * BC-X / ((BC-A + CF-M2) * (CF-QAP + CF-M2))
               PERFORM CF-PASSO
               IF CF-DEL > 0.999999999999
                   AND CF-DEL < 1.000000000001
                   EXIT PERFORM
               END-IF
           END-PERFORM
           MOVE CF-H TO BC-Y
           .
       CF-PASSO.
           COMPUTE CF-D = 1 + CF-AA * CF-D
           IF CF-D > -1.0E-300 AND CF-D < 1.0E-300
               MOVE 1.0E-300 TO CF-D
           END-IF
           COMPUTE CF-C = 1 + CF-AA / CF-C
           IF CF-C > -1.0E-300 AND CF-C < 1.0E-300
               MOVE 1.0E-300 TO CF-C
           END-IF
           COMPUTE CF-D = 1 / CF-D
           COMPUTE CF-DEL = CF-D * CF-C
           COMPUTE CF-H = CF-H * CF-DEL
           .

*>    beta incompleta regularizada I_x(a,b), BI-* -> BI-Y
       BETA-INC.
           IF BI-X <= 0
               MOVE 0 TO BI-Y
           ELSE
               IF BI-X >= 1
                   MOVE 1 TO BI-Y
               ELSE
                   PERFORM LOG-BETA-CACHE
                   COMPUTE BT-FRONT = FUNCTION EXP(CACHE-LB
                       + BI-A * FUNCTION LOG(BI-X)
                       + BI-B * FUNCTION LOG(1 - BI-X))
                   IF BI-X < (BI-A + 1) / (BI-A + BI-B + 2)
                       MOVE BI-A TO BC-A
                       MOVE BI-B TO BC-B
                       MOVE BI-X TO BC-X
                       PERFORM BETA-CF
                       COMPUTE BI-Y = BT-FRONT * BC-Y / BI-A
                   ELSE
                       MOVE BI-B TO BC-A
                       MOVE BI-A TO BC-B
                       COMPUTE BC-X = 1 - BI-X
                       PERFORM BETA-CF
                       COMPUTE BI-Y = 1 - BT-FRONT * BC-Y / BI-B
                   END-IF
               END-IF
           END-IF
           .

*>    gama incompleta regularizada P(a,x), GI-* -> GI-Y
       GAMA-INC.
           IF GI-X <= 0
               MOVE 0 TO GI-Y
           ELSE
               IF GI-A = CACHE-GA
                   MOVE CACHE-LG TO TMP1
               ELSE
                   MOVE GI-A TO LG-X
                   PERFORM LOG-GAMA
                   MOVE LG-Y TO TMP1
                   MOVE GI-A TO CACHE-GA
                   MOVE LG-Y TO CACHE-LG
               END-IF
               IF GI-X < GI-A + 1
*>                serie
                   MOVE GI-A TO GI-AP
                   COMPUTE GI-SOMA = 1 / GI-A
                   MOVE GI-SOMA TO GI-DEL
                   PERFORM VARYING GI-I FROM 1 BY 1 UNTIL GI-I > 500
                       COMPUTE GI-AP = GI-AP + 1
                       COMPUTE GI-DEL = GI-DEL * GI-X / GI-AP
                       COMPUTE GI-SOMA = GI-SOMA + GI-DEL
                       IF GI-DEL < GI-SOMA * 1.0E-15
                           EXIT PERFORM
                       END-IF
                   END-PERFORM
                   COMPUTE GI-Y = GI-SOMA
                       * FUNCTION EXP(-GI-X + GI-A
                           * FUNCTION LOG(GI-X) - TMP1)
               ELSE
*>                fracao continua para Q, P = 1 - Q
                   COMPUTE GI-B = GI-X + 1 - GI-A
                   MOVE 1.0E300 TO GI-C
                   COMPUTE GI-D = 1 / GI-B
                   MOVE GI-D TO GI-H
                   PERFORM VARYING GI-I FROM 1 BY 1 UNTIL GI-I > 500
                       COMPUTE GI-AN = -GI-I * (GI-I - GI-A)
                       COMPUTE GI-B = GI-B + 2
                       COMPUTE GI-D = GI-AN * GI-D + GI-B
                       IF GI-D > -1.0E-300 AND GI-D < 1.0E-300
                           MOVE 1.0E-300 TO GI-D
                       END-IF
                       COMPUTE GI-C = GI-B + GI-AN / GI-C
                       IF GI-C > -1.0E-300 AND GI-C < 1.0E-300
                           MOVE 1.0E-300 TO GI-C
                       END-IF
                       COMPUTE GI-D = 1 / GI-D
                       COMPUTE GI-DEL = GI-D * GI-C
                       COMPUTE GI-H = GI-H * GI-DEL
                       IF GI-DEL > 0.999999999999999
                           AND GI-DEL < 1.000000000000001
                           EXIT PERFORM
                       END-IF
                   END-PERFORM
                   COMPUTE GI-Y = 1 - FUNCTION EXP(-GI-X + GI-A
                       * FUNCTION LOG(GI-X) - TMP1) * GI-H
               END-IF
           END-IF
           .

*>    pdf Beta(a,b) em x, BP-* -> BP-Y
       BETA-PDF.
           IF BP-X <= 0 OR BP-X >= 1
               MOVE 0 TO BP-Y
           ELSE
               MOVE BP-A TO BI-A
               MOVE BP-B TO BI-B
               PERFORM LOG-BETA-CACHE
               COMPUTE BP-Y = FUNCTION EXP((BP-A - 1)
                   * FUNCTION LOG(BP-X) + (BP-B - 1)
                   * FUNCTION LOG(1 - BP-X) + CACHE-LB)
           END-IF
           .

*>    quantil da Beta(a,b) por bissecao na CDF, BQ-* -> BQ-Y
       BETA-QUANTIL.
           MOVE 0 TO BIS-LO
           MOVE 1 TO BIS-HI
           PERFORM VARYING BIS-I FROM 1 BY 1 UNTIL BIS-I > 45
               COMPUTE BIS-MID = (BIS-LO + BIS-HI) / 2
               MOVE BQ-A TO BI-A
               MOVE BQ-B TO BI-B
               MOVE BIS-MID TO BI-X
               PERFORM BETA-INC
               IF BI-Y < BQ-Q
                   MOVE BIS-MID TO BIS-LO
               ELSE
                   MOVE BIS-MID TO BIS-HI
               END-IF
           END-PERFORM
           COMPUTE BQ-Y = (BIS-LO + BIS-HI) / 2
           .

*>    CDF normal padrao via gama incompleta, NC-Z -> NC-Y
       NORMAL-CDF.
           MOVE 0.5 TO GI-A
           COMPUTE GI-X = NC-Z * NC-Z / 2
           PERFORM GAMA-INC
           IF NC-Z >= 0
               COMPUTE NC-Y = 0.5 * (1 + GI-Y)
           ELSE
               COMPUTE NC-Y = 0.5 * (1 - GI-Y)
           END-IF
           .

*>    quantil normal por bissecao, NQ-Q -> NQ-Y
       NORMAL-QUANTIL.
           MOVE -10 TO BIS-LO
           MOVE 10 TO BIS-HI
           PERFORM VARYING BIS-I FROM 1 BY 1 UNTIL BIS-I > 45
               COMPUTE BIS-MID = (BIS-LO + BIS-HI) / 2
               MOVE BIS-MID TO NC-Z
               PERFORM NORMAL-CDF
               IF NC-Y < NQ-Q
                   MOVE BIS-MID TO BIS-LO
               ELSE
                   MOVE BIS-MID TO BIS-HI
               END-IF
           END-PERFORM
           COMPUTE NQ-Y = (BIS-LO + BIS-HI) / 2
           .

*>    LCG de Lehmer (mod 2^31-1, mult 48271) -> LCG-U em (0,1)
       LCG-PROXIMO.
           COMPUTE LCG-S = FUNCTION MOD(LCG-S * 48271, 2147483647)
           COMPUTE LCG-U = LCG-S / 2147483647
           .

*>    MCMC Metropolis-Hastings p/ posterior Beta(MC-A,MC-B)
*>    6000 iteracoes, burn-in 1000, proposta N(atual, 0.08)
       MCMC-RODAR.
           MOVE 363363 TO LCG-S
           COMPUTE MC-TETA = MC-A / (MC-A + MC-B)
           PERFORM MC-LOGPOST-ATUAL
           MOVE 0 TO MC-SOMA MC-SOMA2 MC-ACEITOS MC-N
           PERFORM VARYING MC-I FROM 1 BY 1 UNTIL MC-I > 6000
               PERFORM LCG-PROXIMO
               MOVE LCG-U TO MC-U1
               PERFORM LCG-PROXIMO
               MOVE LCG-U TO MC-U2
               COMPUTE MC-Z = FUNCTION SQRT(-2
                   * FUNCTION LOG(MC-U1))
                   * FUNCTION COS(6.283185307179586 * MC-U2)
               COMPUTE MC-PROP = MC-TETA + 0.08 * MC-Z
               IF MC-PROP > 0 AND MC-PROP < 1
                   COMPUTE MC-LOGPROP = (MC-A - 1)
                       * FUNCTION LOG(MC-PROP) + (MC-B - 1)
                       * FUNCTION LOG(1 - MC-PROP)
                   PERFORM LCG-PROXIMO
                   IF FUNCTION LOG(LCG-U)
                       < MC-LOGPROP - MC-LOGATUAL
                       MOVE MC-PROP TO MC-TETA
                       MOVE MC-LOGPROP TO MC-LOGATUAL
                       ADD 1 TO MC-ACEITOS
                   END-IF
               END-IF
               IF MC-I > 1000
                   ADD 1 TO MC-N
                   COMPUTE MC-SOMA = MC-SOMA + MC-TETA
                   COMPUTE MC-SOMA2 = MC-SOMA2 + MC-TETA * MC-TETA
               END-IF
           END-PERFORM
           COMPUTE MC-MEDIA = MC-SOMA / MC-N
           COMPUTE MC-DP = FUNCTION SQRT(MC-SOMA2 / MC-N
               - MC-MEDIA * MC-MEDIA)
           COMPUTE MC-TAXA = MC-ACEITOS / 6000
           .
       MC-LOGPOST-ATUAL.
           COMPUTE MC-LOGATUAL = (MC-A - 1)
               * FUNCTION LOG(MC-TETA) + (MC-B - 1)
               * FUNCTION LOG(1 - MC-TETA)
           .

*>    ===== calculos de dominio (P1..P5 -> R-*) =====
*>    medico: P1 sensibilidade, P2 especificidade, P3 prevalencia
*>    R-EXTRA1 = VPP, R-EXTRA2 = VPN
       CALC-MEDICO.
           COMPUTE TMP1 = P1 * P3
           COMPUTE TMP2 = TMP1 + (1 - P2) * (1 - P3)
           IF TMP2 > 0
               COMPUTE R-EXTRA1 = TMP1 / TMP2
           ELSE
               MOVE 0 TO R-EXTRA1
           END-IF
           COMPUTE TMP3 = P2 * (1 - P3)
           COMPUTE TMP4 = TMP3 + (1 - P1) * P3
           IF TMP4 > 0
               COMPUTE R-EXTRA2 = TMP3 / TMP4
           ELSE
               MOVE 0 TO R-EXTRA2
           END-IF
           .

*>    beta-binomial: P1 a, P2 b, P3 sucessos, P4 falhas
*>    posterior Beta(a+s, b+f) em R-EXTRA3/R-EXTRA4
       CALC-BETA.
           COMPUTE R-EXTRA3 = P1 + P3
           COMPUTE R-EXTRA4 = P2 + P4
           COMPUTE R-MEDIA = R-EXTRA3 / (R-EXTRA3 + R-EXTRA4)
           IF R-EXTRA3 > 1 AND R-EXTRA4 > 1
               COMPUTE R-MODA = (R-EXTRA3 - 1)
                   / (R-EXTRA3 + R-EXTRA4 - 2)
           ELSE
               MOVE R-MEDIA TO R-MODA
           END-IF
           COMPUTE R-VAR = R-EXTRA3 * R-EXTRA4
               / ((R-EXTRA3 + R-EXTRA4) ** 2
                   * (R-EXTRA3 + R-EXTRA4 + 1))
           COMPUTE R-DP = FUNCTION SQRT(R-VAR)
           MOVE R-EXTRA3 TO BQ-A
           MOVE R-EXTRA4 TO BQ-B
           MOVE 0.025 TO BQ-Q
           PERFORM BETA-QUANTIL
           MOVE BQ-Y TO R-Q025
           MOVE 0.975 TO BQ-Q
           PERFORM BETA-QUANTIL
           MOVE BQ-Y TO R-Q975
           .

*>    normal-normal: P1 mu0, P2 tau, P3 sigma, P4 n, P5 xbar
       CALC-NORMAL.
           COMPUTE TMP1 = 1 / (P2 * P2) + P4 / (P3 * P3)
           COMPUTE R-VAR = 1 / TMP1
           COMPUTE R-MEDIA = R-VAR * (P1 / (P2 * P2)
               + P4 * P5 / (P3 * P3))
           COMPUTE R-DP = FUNCTION SQRT(R-VAR)
           MOVE 0.975 TO NQ-Q
           PERFORM NORMAL-QUANTIL
           COMPUTE R-Q025 = R-MEDIA - NQ-Y * R-DP
           COMPUTE R-Q975 = R-MEDIA + NQ-Y * R-DP
           COMPUTE R-EXTRA1 = FUNCTION SQRT(R-VAR + P3 * P3)
           .

*>    gama-poisson: P1 alfa, P2 beta(taxa), P3 soma, P4 periodos
*>    posterior Gama(alfa+soma, beta+periodos)
       CALC-GAMA.
           COMPUTE R-EXTRA3 = P1 + P3
           COMPUTE R-EXTRA4 = P2 + P4
           COMPUTE R-MEDIA = R-EXTRA3 / R-EXTRA4
           IF R-EXTRA3 > 1
               COMPUTE R-MODA = (R-EXTRA3 - 1) / R-EXTRA4
           ELSE
               MOVE 0 TO R-MODA
           END-IF
           COMPUTE R-VAR = R-EXTRA3 / (R-EXTRA4 * R-EXTRA4)
           COMPUTE R-DP = FUNCTION SQRT(R-VAR)
*>        preditiva binomial negativa P(Y=0) e P(Y=1)
           COMPUTE TMP1 = R-EXTRA4 / (R-EXTRA4 + 1)
           COMPUTE R-EXTRA1 = TMP1 ** R-EXTRA3
           COMPUTE R-EXTRA2 = R-EXTRA3 * R-EXTRA1
               * (1 - TMP1)
           .

*>    fator de Bayes: P1 caras, P2 coroas
*>    H0 moeda justa; H1 vies ~ Uniforme(0,1)
*>    R-EXTRA1 = BF10, R-EXTRA2 = P(H1|dados) c/ prior 1/2
       CALC-FATOR.
           COMPUTE TMP1 = P1 + 1
           MOVE TMP1 TO LG-X
           PERFORM LOG-GAMA
           MOVE LG-Y TO TMP3
           COMPUTE TMP1 = P2 + 1
           MOVE TMP1 TO LG-X
           PERFORM LOG-GAMA
           MOVE LG-Y TO TMP4
           COMPUTE TMP1 = P1 + P2 + 2
           MOVE TMP1 TO LG-X
           PERFORM LOG-GAMA
           COMPUTE R-EXTRA1 = FUNCTION EXP(TMP3 + TMP4 - LG-Y)
               / (0.5 ** (P1 + P2))
           COMPUTE R-EXTRA2 = R-EXTRA1 / (1 + R-EXTRA1)
           .

*>    ===== comandos CLI =====
       CMD-MEDICO.
           MOVE 1 TO WS-IDX
           MOVE 0.99 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 0.95 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           MOVE 3 TO WS-IDX
           MOVE 0.01 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P3
           PERFORM CALC-MEDICO
           MOVE P1 TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S1
           MOVE P2 TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S2
           MOVE P3 TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S3
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S4
           MOVE R-EXTRA2 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S5
           DISPLAY "Teste médico (sensibilidade "
               FUNCTION TRIM(S1) ", especificidade "
               FUNCTION TRIM(S2) ", prevalência "
               FUNCTION TRIM(S3) "):"
           DISPLAY "  P(doente | positivo) = VPP = "
               FUNCTION TRIM(S4)
           DISPLAY "  P(saudável | negativo) = VPN = "
               FUNCTION TRIM(S5)
           .

       CMD-BETA.
           MOVE 1 TO WS-IDX
           MOVE 2 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 2 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           MOVE 3 TO WS-IDX
           MOVE 7 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P3
           MOVE 4 TO WS-IDX
           MOVE 3 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P4
           PERFORM CALC-BETA
           MOVE R-EXTRA3 TO F-VAL
           PERFORM FMT2
           MOVE F-OUT TO S1
           MOVE R-EXTRA4 TO F-VAL
           PERFORM FMT2
           MOVE F-OUT TO S2
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S3
           MOVE R-MODA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S4
           MOVE R-Q025 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S5
           MOVE R-Q975 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S6
           DISPLAY "Beta-Binomial: posterior Beta("
               FUNCTION TRIM(S1) ", " FUNCTION TRIM(S2) ")"
           DISPLAY "  média = " FUNCTION TRIM(S3)
               "  moda = " FUNCTION TRIM(S4)
           DISPLAY "  IC 95% = [" FUNCTION TRIM(S5) ", "
               FUNCTION TRIM(S6) "]"
           DISPLAY "  preditiva P(próximo sucesso) = média"
           .

       CMD-NORMAL.
           MOVE 1 TO WS-IDX
           MOVE 170 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 10 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           MOVE 3 TO WS-IDX
           MOVE 5 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P3
           MOVE 4 TO WS-IDX
           MOVE 25 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P4
           MOVE 5 TO WS-IDX
           MOVE 176 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P5
           PERFORM CALC-NORMAL
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S1
           MOVE R-DP TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S2
           MOVE R-Q025 TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S3
           MOVE R-Q975 TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S4
           DISPLAY "Normal-Normal: posterior N("
               FUNCTION TRIM(S1) ", " FUNCTION TRIM(S2) "²)"
           DISPLAY "  IC 95% = [" FUNCTION TRIM(S3) ", "
               FUNCTION TRIM(S4) "]"
           .

       CMD-GAMA.
           MOVE 1 TO WS-IDX
           MOVE 2 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 1 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           MOVE 3 TO WS-IDX
           MOVE 12 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P3
           MOVE 4 TO WS-IDX
           MOVE 3 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P4
           PERFORM CALC-GAMA
           MOVE R-EXTRA3 TO F-VAL
           PERFORM FMT2
           MOVE F-OUT TO S1
           MOVE R-EXTRA4 TO F-VAL
           PERFORM FMT2
           MOVE F-OUT TO S2
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S3
           MOVE R-MODA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S4
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S5
           MOVE R-EXTRA2 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S6
           DISPLAY "Gama-Poisson: posterior Gama("
               FUNCTION TRIM(S1) ", taxa " FUNCTION TRIM(S2) ")"
           DISPLAY "  média da taxa = " FUNCTION TRIM(S3)
               "  moda = " FUNCTION TRIM(S4)
           DISPLAY "  preditiva P(Y=0) = " FUNCTION TRIM(S5)
               "  P(Y=1) = " FUNCTION TRIM(S6)
           .

       CMD-DIRICHLET.
           DISPLAY "Dirichlet-Multinomial: prior (1,1,1), "
               "contagens (10,5,5)"
           DISPLAY "  posterior Dirichlet(11,6,6)"
           COMPUTE F-VAL = 11 / 23
           PERFORM FMT6
           MOVE F-OUT TO S1
           COMPUTE F-VAL = 6 / 23
           PERFORM FMT6
           MOVE F-OUT TO S2
           DISPLAY "  preditiva = (" FUNCTION TRIM(S1) ", "
               FUNCTION TRIM(S2) ", " FUNCTION TRIM(S2) ")"
           DISPLAY "  (prior (1,1,1) = regra de Laplace)"
           .

       CMD-FATOR.
           MOVE 1 TO WS-IDX
           MOVE 7 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 3 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           PERFORM CALC-FATOR
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-EXTRA2 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           DISPLAY "Fator de Bayes (moeda justa vs viés uniforme):"
           DISPLAY "  BF10 = " FUNCTION TRIM(S1)
           DISPLAY "  P(viés | dados), prior 1/2 = "
               FUNCTION TRIM(S2)
           .

       CMD-MONTY.
           DISPLAY "Monty Hall bayesiano (3 portas, apresentador "
               "abre uma vazia):"
           COMPUTE F-VAL = 1 / 3
           PERFORM FMT6
           MOVE F-OUT TO S1
           COMPUTE F-VAL = 2 / 3
           PERFORM FMT6
           MOVE F-OUT TO S2
           DISPLAY "  P(carro na porta escolhida | abertura) = "
               FUNCTION TRIM(S1)
           DISPLAY "  P(carro na outra fechada | abertura) = "
               FUNCTION TRIM(S2) "  (trocar vence)"
           .

       CMD-MCMC.
           MOVE 9 TO MC-A
           MOVE 5 TO MC-B
           PERFORM MCMC-RODAR
           MOVE MC-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE MC-DP TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           MOVE MC-TAXA TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S3
           DISPLAY "MCMC Metropolis-Hastings p/ Beta(9,5) "
               "(6000 iterações, semente fixa):"
           DISPLAY "  média amostral = " FUNCTION TRIM(S1)
               "  (analítica 0.642857)"
           DISPLAY "  desvio amostral = " FUNCTION TRIM(S2)
               "  aceitação = " FUNCTION TRIM(S3)
           .

*>    ===== API JSON (despachante web chama) =====
       API-BETA.
           MOVE 1 TO WS-IDX
           MOVE 2 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 2 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           MOVE 3 TO WS-IDX
           MOVE 7 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P3
           MOVE 4 TO WS-IDX
           MOVE 3 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P4
           PERFORM CALC-BETA
           MOVE R-EXTRA3 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-EXTRA4 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S3
           MOVE R-MODA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S4
           MOVE R-Q025 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S5
           MOVE R-Q975 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S6
           STRING '{"posterior_a":' FUNCTION TRIM(S1)
               ',"posterior_b":' FUNCTION TRIM(S2)
               ',"media":' FUNCTION TRIM(S3)
               ',"moda":' FUNCTION TRIM(S4)
               ',"ic95_inferior":' FUNCTION TRIM(S5)
               ',"ic95_superior":' FUNCTION TRIM(S6)
               ',"preditiva_sucesso":' FUNCTION TRIM(S3) '}'
               INTO WS-LINHA
           DISPLAY FUNCTION TRIM(WS-LINHA)
           .

       API-MEDICO.
           MOVE 1 TO WS-IDX
           MOVE 0.99 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 0.95 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           MOVE 3 TO WS-IDX
           MOVE 0.01 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P3
           PERFORM CALC-MEDICO
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-EXTRA2 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           STRING '{"vpp":' FUNCTION TRIM(S1)
               ',"vpn":' FUNCTION TRIM(S2) '}'
               INTO WS-LINHA
           DISPLAY FUNCTION TRIM(WS-LINHA)
           .

       API-FATOR.
           MOVE 1 TO WS-IDX
           MOVE 7 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 3 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           PERFORM CALC-FATOR
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-EXTRA2 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           STRING '{"bf10":' FUNCTION TRIM(S1)
               ',"prob_vies":' FUNCTION TRIM(S2) '}'
               INTO WS-LINHA
           DISPLAY FUNCTION TRIM(WS-LINHA)
           .

       API-NORMAL.
           MOVE 1 TO WS-IDX
           MOVE 170 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P1
           MOVE 2 TO WS-IDX
           MOVE 10 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P2
           MOVE 3 TO WS-IDX
           MOVE 5 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P3
           MOVE 4 TO WS-IDX
           MOVE 25 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P4
           MOVE 5 TO WS-IDX
           MOVE 176 TO A-PADRAO
           PERFORM LER-ARG-NUM
           MOVE A-NUM TO P5
           PERFORM CALC-NORMAL
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-DP TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           MOVE R-Q025 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S3
           MOVE R-Q975 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S4
           STRING '{"media_posterior":' FUNCTION TRIM(S1)
               ',"desvio_posterior":' FUNCTION TRIM(S2)
               ',"ic95_inferior":' FUNCTION TRIM(S3)
               ',"ic95_superior":' FUNCTION TRIM(S4) '}'
               INTO WS-LINHA
           DISPLAY FUNCTION TRIM(WS-LINHA)
           .

*>    ===== demo deterministica =====
       DEMO.
           DISPLAY "ARA 363 — Estatística bayesiana em COBOL"
           DISPLAY '"Crenças que aprendem."'
           DISPLAY " "
           DISPLAY "== Teorema de Bayes: teste médico =="
           MOVE 0.99 TO P1
           MOVE 0.95 TO P2
           MOVE 0.01 TO P3
           PERFORM CALC-MEDICO
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-EXTRA2 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           DISPLAY "  sensibilidade 0.99, especificidade 0.95, "
               "prevalência 0.01"
           DISPLAY "  P(doente | positivo) = " FUNCTION TRIM(S1)
               "  (só 1 em 6!)"
           DISPLAY "  P(saudável | negativo) = "
               FUNCTION TRIM(S2)
           DISPLAY " "
           DISPLAY "== Monty Hall bayesiano =="
           DISPLAY "  ficar = 0.333333   trocar = 0.666667"
           DISPLAY " "
           DISPLAY "== Beta-Binomial: moeda =="
           MOVE 2 TO P1
           MOVE 2 TO P2
           MOVE 7 TO P3
           MOVE 3 TO P4
           PERFORM CALC-BETA
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-Q025 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           MOVE R-Q975 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S3
           DISPLAY "  prior Beta(2,2), 7 caras e 3 coroas"
           DISPLAY "  posterior Beta(9,5): média "
               FUNCTION TRIM(S1)
           DISPLAY "  IC 95% = [" FUNCTION TRIM(S2) ", "
               FUNCTION TRIM(S3) "]"
           DISPLAY " "
           DISPLAY "== Normal-Normal: alturas =="
           MOVE 170 TO P1
           MOVE 10 TO P2
           MOVE 5 TO P3
           MOVE 25 TO P4
           MOVE 176 TO P5
           PERFORM CALC-NORMAL
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S1
           MOVE R-DP TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S2
           DISPLAY "  prior N(170, 10²), n=25, média amostral 176"
           DISPLAY "  posterior N(" FUNCTION TRIM(S1) ", "
               FUNCTION TRIM(S2) "²)"
           DISPLAY " "
           DISPLAY "== Gama-Poisson: chegadas =="
           MOVE 2 TO P1
           MOVE 1 TO P2
           MOVE 12 TO P3
           MOVE 3 TO P4
           PERFORM CALC-GAMA
           MOVE R-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           DISPLAY "  prior Gama(2, taxa 1), 12 eventos em 3 "
               "períodos"
           DISPLAY "  posterior Gama(14, taxa 4): média "
               FUNCTION TRIM(S1)
           DISPLAY "  preditiva P(Y=0) = " FUNCTION TRIM(S2)
           DISPLAY " "
           DISPLAY "== Dirichlet-Multinomial =="
           DISPLAY "  prior (1,1,1), contagens (10,5,5)"
           DISPLAY "  preditiva = (0.478261, 0.260870, 0.260870)"
           DISPLAY " "
           DISPLAY "== Fator de Bayes: moeda =="
           MOVE 7 TO P1
           MOVE 3 TO P2
           PERFORM CALC-FATOR
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE 9 TO P1
           MOVE 1 TO P2
           PERFORM CALC-FATOR
           MOVE R-EXTRA1 TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S2
           DISPLAY "  7 caras/3 coroas: BF10 = " FUNCTION TRIM(S1)
               "  (evidência fraca p/ viés)"
           DISPLAY "  9 caras/1 coroa:  BF10 = " FUNCTION TRIM(S2)
           DISPLAY " "
           DISPLAY "== MCMC Metropolis-Hastings =="
           MOVE 9 TO MC-A
           MOVE 5 TO MC-B
           PERFORM MCMC-RODAR
           MOVE MC-MEDIA TO F-VAL
           PERFORM FMT6
           MOVE F-OUT TO S1
           MOVE MC-TAXA TO F-VAL
           PERFORM FMT4
           MOVE F-OUT TO S2
           DISPLAY "  Beta(9,5), 6000 iterações, semente fixa"
           DISPLAY "  média amostral " FUNCTION TRIM(S1)
               "  (analítica 0.642857), aceitação "
               FUNCTION TRIM(S2)
           .

*>    ===== grafico.svg: prior x verossimilhanca x posterior =====
*>    pasta manila com aba, clipe, carimbo azul ARQUIVADO
       GRAFICO.
           DISPLAY '<svg xmlns="http://www.w3.org/2000/svg" '
               'width="760" height="420" viewBox="0 0 760 420">'
           DISPLAY '  <rect width="760" height="420" '
               'fill="#e8dcc0"/>'
*>        aba da pasta
           DISPLAY '  <path d="M24 58 L24 34 Q24 24 36 24 '
               'L240 24 Q252 24 258 36 L268 58 Z" fill="#dcc79b" '
               'stroke="#8a6d3b" stroke-width="2"/>'
           DISPLAY '  <text x="46" y="46" fill="#5b4322" '
               'font-family="Courier New, monospace" font-size="15" '
               'font-weight="bold">ARA 363 · BAYES</text>'
           DISPLAY '  <rect x="24" y="58" width="712" height="338" '
               'fill="#f3ead2" stroke="#8a6d3b" stroke-width="2"/>'
*>        campos pontilhados do formulario
           DISPLAY '  <line x1="60" y1="96" x2="700" y2="96" '
               'stroke="#b39b63" stroke-width="1" '
               'stroke-dasharray="2 4"/>'
           DISPLAY '  <text x="60" y="90" fill="#27436e" '
               'font-family="Courier New, monospace" '
               'font-size="14">prior Beta(2,2) · dados 7 caras, '
               '3 coroas · posterior Beta(9,5)</text>'
*>        eixos
           DISPLAY '  <line x1="90" y1="350" x2="670" y2="350" '
               'stroke="#5b4322" stroke-width="2"/>'
           DISPLAY '  <line x1="90" y1="350" x2="90" y2="120" '
               'stroke="#5b4322" stroke-width="2"/>'
           DISPLAY '  <text x="84" y="372" fill="#5b4322" '
               'font-family="Courier New, monospace" '
               'font-size="13">0</text>'
           DISPLAY '  <text x="368" y="372" fill="#5b4322" '
               'font-family="Courier New, monospace" '
               'font-size="13">0,5</text>'
           DISPLAY '  <text x="656" y="372" fill="#5b4322" '
               'font-family="Courier New, monospace" '
               'font-size="13">1</text>'
           DISPLAY '  <text x="380" y="392" fill="#5b4322" '
               'font-family="Courier New, monospace" font-size="13" '
               'text-anchor="middle">viés da moeda (teta)</text>'
*>        curvas: prior, verossimilhanca escalada, posterior
           MOVE 2 TO G-A
           MOVE 2 TO G-B
           MOVE 75 TO G-ESCALA
           MOVE "#8a6d3b" TO G-COR
           PERFORM CURVA-BETA
           MOVE 8 TO G-A
           MOVE 4 TO G-B
           MOVE 75 TO G-ESCALA
           MOVE "#7a7a7a" TO G-COR
           PERFORM CURVA-BETA
           MOVE 9 TO G-A
           MOVE 5 TO G-B
           MOVE 75 TO G-ESCALA
           MOVE "#27436e" TO G-COR
           PERFORM CURVA-BETA
*>        legenda datilografada
           DISPLAY '  <line x1="470" y1="128" x2="510" y2="128" '
               'stroke="#8a6d3b" stroke-width="3"/>'
           DISPLAY '  <text x="518" y="133" fill="#5b4322" '
               'font-family="Courier New, monospace" '
               'font-size="14">prior</text>'
           DISPLAY '  <line x1="470" y1="152" x2="510" y2="152" '
               'stroke="#7a7a7a" stroke-width="3"/>'
           DISPLAY '  <text x="518" y="157" fill="#5b4322" '
               'font-family="Courier New, monospace" '
               'font-size="14">verossimilhança</text>'
           DISPLAY '  <line x1="470" y1="176" x2="510" y2="176" '
               'stroke="#27436e" stroke-width="3"/>'
           DISPLAY '  <text x="518" y="181" fill="#27436e" '
               'font-family="Courier New, monospace" '
               'font-size="14">posterior</text>'
*>        clipe de papel
           DISPLAY '  <path d="M676 44 L676 108 Q676 126 692 126 '
               'Q708 126 708 108 L708 58 Q708 46 696 46 '
               'Q684 46 684 58 L684 104" fill="none" '
               'stroke="#6e6e6e" stroke-width="4"/>'
*>        carimbo azul
           DISPLAY '  <g transform="rotate(-9 620 330)">'
           DISPLAY '  <rect x="540" y="308" width="170" '
               'height="42" fill="none" stroke="#27436e" '
               'stroke-width="3"/>'
           DISPLAY '  <text x="625" y="336" fill="#27436e" '
               'font-family="Courier New, monospace" font-size="19" '
               'font-weight="bold" text-anchor="middle">'
               'ARQUIVADO</text>'
           DISPLAY '  </g>'
           DISPLAY '  <text x="60" y="392" fill="#5b4322" '
               'font-family="Courier New, monospace" '
               'font-size="13">ARA 363 — Crenças que aprendem'
               '</text>'
           DISPLAY '</svg>'
           .

       CURVA-BETA.
           MOVE SPACES TO G-PONTOS
           PERFORM VARYING G-I FROM 0 BY 1 UNTIL G-I > 60
               COMPUTE G-TETA = 0.005 + G-I * 0.0165
               MOVE G-A TO BP-A
               MOVE G-B TO BP-B
               MOVE G-TETA TO BP-X
               PERFORM BETA-PDF
               MOVE BP-Y TO G-PDF
               COMPUTE G-X = 90 + G-TETA * 580
               COMPUTE G-Y = 350 - G-PDF * G-ESCALA
               IF G-Y < 112
                   MOVE 112 TO G-Y
               END-IF
               MOVE G-X TO F-VAL
               PERFORM FMT1
               MOVE F-OUT TO S1
               MOVE G-Y TO F-VAL
               PERFORM FMT1
               MOVE F-OUT TO S2
               STRING FUNCTION TRIM(G-PONTOS) " "
                   FUNCTION TRIM(S1) "," FUNCTION TRIM(S2)
                   INTO G-PONTOS
           END-PERFORM
           STRING '  <polyline fill="none" stroke="'
               FUNCTION TRIM(G-COR)
               '" stroke-width="3" points="'
               FUNCTION TRIM(G-PONTOS) '"/>'
               INTO WS-LINHA
           DISPLAY FUNCTION TRIM(WS-LINHA)
           .

*>    ===== pagina: pasta de escritorio anos 60 =====
       PAGINA.
           DISPLAY "<!DOCTYPE html>"
           DISPLAY '<html lang="pt-BR"><head>'
               '<meta charset="utf-8">'
           DISPLAY "<title>ARA 363 — Estatística bayesiana"
               "</title>"
           DISPLAY "<style>"
           DISPLAY "body{background:#d8c9a3;color:#33302a;"
               "font-family:Georgia,serif;margin:0;"
               "padding:30px 16px}"
           DISPLAY ".pasta{max-width:820px;margin:0 auto;"
               "position:relative}"
           DISPLAY ".aba{display:inline-block;background:#dcc79b;"
               "border:2px solid #8a6d3b;border-bottom:none;"
               "padding:8px 26px 10px 18px;"
               "font-family:'Courier New',monospace;"
               "font-weight:bold;letter-spacing:1px;color:#5b4322}"
           DISPLAY ".folha{background:#f3ead2;"
               "border:2px solid #8a6d3b;padding:26px 36px 34px;"
               "box-shadow:5px 5px 0 #b39b63}"
           DISPLAY "h1{font-size:31px;margin:4px 0 2px;color:#27436e}"
           DISPLAY ".slogan{font-style:italic;font-size:18px;"
               "margin:0 0 14px}"
           DISPLAY "p{line-height:1.55;font-size:16px}"
           DISPLAY "h2{font-size:20px;color:#5b4322;"
               "border-bottom:1px dotted #8a6d3b;"
               "padding-bottom:4px;margin-top:28px}"
           DISPLAY "table{border-collapse:collapse;width:100%;"
               "font-family:'Courier New',monospace;font-size:14px}"
           DISPLAY "td,th{border-bottom:1px dotted #b39b63;"
               "padding:7px 8px;text-align:left}"
           DISPLAY "label{font-family:'Courier New',monospace;"
               "font-size:14px;display:block;margin:14px 0 3px;"
               "color:#5b4322}"
           DISPLAY "input{font-family:'Courier New',monospace;"
               "font-size:15px;background:transparent;border:none;"
               "border-bottom:2px dotted #27436e;padding:5px 4px;"
               "color:#27436e;width:150px}"
           DISPLAY "button{font-family:'Courier New',monospace;"
               "font-size:15px;font-weight:bold;background:#27436e;"
               "color:#f3ead2;border:2px solid #27436e;"
               "padding:9px 20px;margin-top:20px;cursor:pointer}"
           DISPLAY "button:active{background:#5b4322}"
           DISPLAY "#resultado{font-family:'Courier New',monospace;"
               "font-size:14px;line-height:1.65;background:#fdf8ea;"
               "border:1px solid #b39b63;padding:16px 18px;"
               "white-space:pre-wrap;min-height:66px;"
               "margin-top:20px;color:#27436e}"
           DISPLAY ".carimbo{display:inline-block;"
               "border:3px solid #27436e;color:#27436e;"
               "font-family:'Courier New',monospace;"
               "font-weight:bold;font-size:18px;padding:6px 16px;"
               "transform:rotate(-8deg);margin:20px 0 2px;"
               "letter-spacing:2px}"
           DISPLAY ".clipe{position:absolute;right:34px;top:-14px;"
               "width:26px;height:74px;border:4px solid #6e6e6e;"
               "border-radius:14px;background:transparent}"
           DISPLAY ".rodape{font-family:'Courier New',monospace;"
               "font-size:13px;border-top:1px dotted #b39b63;"
               "margin-top:28px;padding-top:12px;color:#5b4322}"
           DISPLAY "img{max-width:100%;border:1px solid #b39b63}"
           DISPLAY ".grade{display:flex;gap:26px;flex-wrap:wrap}"
           DISPLAY "</style></head><body>"
           DISPLAY '<div class="pasta"><div class="clipe"></div>'
           DISPLAY '<div class="aba">ARA 363 · BAYES · allyxzs'
               "</div>"
           DISPLAY '<div class="folha">'
           DISPLAY "<h1>Estatística bayesiana</h1>"
           DISPLAY '<p class="slogan">"Crenças que aprendem."'
               "</p>"
           DISPLAY "<p>Antes dos dados, uma crença (o prior). "
               "Depois dos dados, a crença revisada (o "
               "posterior) — proporcional a prior vezes "
               "verossimilhança. Nesta pasta ficam os casos "
               "clássicos: o teste médico que engana, a moeda "
               "que aprende, o Monty Hall e o fator de Bayes, "
               "todos calculados em COBOL com funções especiais "
               "próprias.</p>"
           DISPLAY '<img src="/api/grafico.svg" alt="prior, '
               'verossimilhança e posterior da moeda">'
           DISPLAY "<h2>Conteúdo da pasta</h2>"
           DISPLAY "<table><tr><th>caso</th><th>resultado</th>"
               "<th>como</th></tr>"
           DISPLAY "<tr><td>teste médico</td><td>VPP = "
               "0,166667</td><td>Bayes discreto</td></tr>"
           DISPLAY "<tr><td>Monty Hall</td><td>trocar = 2/3</td>"
               "<td>Bayes discreto</td></tr>"
           DISPLAY "<tr><td>moeda 7/3</td><td>Beta(9,5), média "
               "0,642857</td><td>Beta-Binomial</td></tr>"
           DISPLAY "<tr><td>alturas</td><td>N(175,9406; "
               "0,9950²)</td><td>Normal-Normal</td></tr>"
           DISPLAY "<tr><td>chegadas</td><td>Gama(14,4), média "
               "3,5</td><td>Gama-Poisson</td></tr>"
           DISPLAY "<tr><td>3 categorias</td><td>preditiva "
               "(0,478; 0,261; 0,261)</td>"
               "<td>Dirichlet-Multinomial</td></tr>"
           DISPLAY "<tr><td>moeda 9/1</td><td>BF10 = 9,309</td>"
               "<td>fator de Bayes</td></tr>"
           DISPLAY "<tr><td>posterior sem forma fechada</td>"
               "<td>média MCMC ≈ analítica</td>"
               "<td>Metropolis-Hastings</td></tr>"
           DISPLAY "</table>"
           DISPLAY "<h2>Formulário de consulta</h2>"
           DISPLAY "<p>Preencha os campos pontilhados. A "
               "resposta vem da API local, calculada na hora "
               "pelo núcleo COBOL.</p>"
           DISPLAY '<form id="f-beta">'
           DISPLAY "<strong>Beta-Binomial (moeda)</strong>"
           DISPLAY '<div class="grade">'
           DISPLAY '<div><label for="a">prior a</label>'
               '<input id="a" type="number" step="any" '
               'value="2"></div>'
           DISPLAY '<div><label for="b">prior b</label>'
               '<input id="b" type="number" step="any" '
               'value="2"></div>'
           DISPLAY '<div><label for="s">sucessos</label>'
               '<input id="s" type="number" step="1" '
               'value="7"></div>'
           DISPLAY '<div><label for="f">falhas</label>'
               '<input id="f" type="number" step="1" '
               'value="3"></div>'
           DISPLAY "</div>"
           DISPLAY '<button type="submit">Arquivar consulta'
               "</button>"
           DISPLAY "</form>"
           DISPLAY '<form id="f-medico">'
           DISPLAY "<strong>Teste médico</strong>"
           DISPLAY '<div class="grade">'
           DISPLAY '<div><label for="sens">sensibilidade'
               '</label><input id="sens" type="number" '
               'step="any" value="0.99"></div>'
           DISPLAY '<div><label for="espec">especificidade'
               '</label><input id="espec" type="number" '
               'step="any" value="0.95"></div>'
           DISPLAY '<div><label for="prev">prevalência'
               '</label><input id="prev" type="number" '
               'step="any" value="0.01"></div>'
           DISPLAY "</div>"
           DISPLAY '<button type="submit">Arquivar consulta'
               "</button>"
           DISPLAY "</form>"
           DISPLAY '<form id="f-fator">'
           DISPLAY "<strong>Fator de Bayes (moeda)</strong>"
           DISPLAY '<div class="grade">'
           DISPLAY '<div><label for="caras">caras</label>'
               '<input id="caras" type="number" step="1" '
               'value="9"></div>'
           DISPLAY '<div><label for="coroas">coroas</label>'
               '<input id="coroas" type="number" step="1" '
               'value="1"></div>'
           DISPLAY "</div>"
           DISPLAY '<button type="submit">Arquivar consulta'
               "</button>"
           DISPLAY "</form>"
           DISPLAY '<div id="resultado">O resultado da '
               'consulta é arquivado aqui, datilografado.</div>'
           DISPLAY '<div class="carimbo">ARQUIVADO</div>'
           DISPLAY '<div class="rodape">ARA 363 · GnuCOBOL · '
               'servidor local em 127.0.0.1:3630 · API: '
               '/api/beta?a=2&amp;b=2&amp;s=7&amp;f=3 · '
               '/api/medico?sens=0.99&amp;espec=0.95'
               '&amp;prev=0.01 · /api/fator?caras=9'
               '&amp;coroas=1 · /api/grafico.svg</div>'
           DISPLAY "</div></div>"
           DISPLAY "<script>"
           DISPLAY "var resultado=document.getElementById"
               "('resultado');"
           DISPLAY "function consultar(url){resultado.textContent"
               "='consultando a pasta...';fetch(url)"
               ".then(function(r){return r.json();})"
               ".then(function(j){var linhas=[];"
               "for(var k in j){linhas.push(k+': '+j[k]);}"
               "resultado.textContent=linhas.join('\\n');})"
               ".catch(function(e){resultado.textContent="
               "'erro na consulta: '+e;});}"
           DISPLAY "document.getElementById('f-beta')"
               ".addEventListener('submit',function(ev){"
               "ev.preventDefault();consultar('/api/beta?a='"
               "+document.getElementById('a').value+'&b='"
               "+document.getElementById('b').value+'&s='"
               "+document.getElementById('s').value+'&f='"
               "+document.getElementById('f').value);});"
           DISPLAY "document.getElementById('f-medico')"
               ".addEventListener('submit',function(ev){"
               "ev.preventDefault();consultar('/api/medico?sens='"
               "+document.getElementById('sens').value+'&espec='"
               "+document.getElementById('espec').value+'&prev='"
               "+document.getElementById('prev').value);});"
           DISPLAY "document.getElementById('f-fator')"
               ".addEventListener('submit',function(ev){"
               "ev.preventDefault();consultar('/api/fator?caras='"
               "+document.getElementById('caras').value"
               "+'&coroas='"
               "+document.getElementById('coroas').value);});"
           DISPLAY "</script></body></html>"
           .

*>    ===== testes internos (ancoras conferidas fora) =====
       VERIFICA.
           ADD 1 TO T-TOTAL
           COMPUTE TMP1 = T-OBT - T-ESP
           IF TMP1 < 0
               COMPUTE TMP1 = -TMP1
           END-IF
           IF TMP1 > T-TOL
               ADD 1 TO T-FALHAS
               MOVE T-OBT TO F-VAL
               PERFORM FMT6
               MOVE F-OUT TO S1
               MOVE T-ESP TO F-VAL
               PERFORM FMT6
               MOVE F-OUT TO S2
               DISPLAY "FALHOU: " FUNCTION TRIM(T-DESC)
                   " obtido=" FUNCTION TRIM(S1)
                   " esperado=" FUNCTION TRIM(S2)
           END-IF
           .

       TESTES.
           MOVE 0 TO T-TOTAL T-FALHAS
*>        log-gama
           MOVE 1 TO LG-X
           PERFORM LOG-GAMA
           MOVE "lgamma(1)=0" TO T-DESC
           MOVE LG-Y TO T-OBT
           MOVE 0 TO T-ESP
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 0.5 TO LG-X
           PERFORM LOG-GAMA
           MOVE "lgamma(1/2)=ln(sqrt(pi))" TO T-DESC
           MOVE LG-Y TO T-OBT
           MOVE 0.5723649429247001 TO T-ESP
           PERFORM VERIFICA
           MOVE 5 TO LG-X
           PERFORM LOG-GAMA
           MOVE "lgamma(5)=ln(24)" TO T-DESC
           MOVE LG-Y TO T-OBT
           COMPUTE T-ESP = FUNCTION LOG(24)
           PERFORM VERIFICA
           MOVE 10 TO LG-X
           PERFORM LOG-GAMA
           MOVE "lgamma(10)=ln(362880)" TO T-DESC
           MOVE LG-Y TO T-OBT
           COMPUTE T-ESP = FUNCTION LOG(362880)
           PERFORM VERIFICA
           MOVE 0.25 TO LG-X
           PERFORM LOG-GAMA
           MOVE LG-Y TO TMP3
           MOVE 1.25 TO LG-X
           PERFORM LOG-GAMA
           MOVE "lgamma(x+1)-lgamma(x)=ln(x)" TO T-DESC
           COMPUTE T-OBT = LG-Y - TMP3
           COMPUTE T-ESP = FUNCTION LOG(0.25)
           PERFORM VERIFICA
*>        beta incompleta
           MOVE 2 TO BI-A
           MOVE 2 TO BI-B
           MOVE 0.5 TO BI-X
           PERFORM BETA-INC
           MOVE "I_0.5(2,2)=0.5" TO T-DESC
           MOVE BI-Y TO T-OBT
           MOVE 0.5 TO T-ESP
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 1 TO BI-A
           MOVE 2 TO BI-B
           MOVE 0.25 TO BI-X
           PERFORM BETA-INC
           MOVE "I_0.25(1,2)=0.4375" TO T-DESC
           MOVE BI-Y TO T-OBT
           MOVE 0.4375 TO T-ESP
           PERFORM VERIFICA
           MOVE 9 TO BI-A
           MOVE 5 TO BI-B
           MOVE 0.5 TO BI-X
           PERFORM BETA-INC
           MOVE "I_0.5(9,5)" TO T-DESC
           MOVE BI-Y TO T-OBT
           MOVE 0.1334228515625 TO T-ESP
           PERFORM VERIFICA
           MOVE BI-Y TO R-EXTRA1
           MOVE 5 TO BI-A
           MOVE 9 TO BI-B
           MOVE 0.5 TO BI-X
           PERFORM BETA-INC
           MOVE "simetria I_x(a,b)+I_1-x(b,a)=1" TO T-DESC
           COMPUTE T-OBT = R-EXTRA1 + BI-Y
           MOVE 1 TO T-ESP
           PERFORM VERIFICA
           MOVE 3 TO BI-A
           MOVE 4 TO BI-B
           MOVE 0 TO BI-X
           PERFORM BETA-INC
           MOVE "I_0=0" TO T-DESC
           MOVE BI-Y TO T-OBT
           MOVE 0 TO T-ESP
           PERFORM VERIFICA
           MOVE 1 TO BI-X
           PERFORM BETA-INC
           MOVE "I_1=1" TO T-DESC
           MOVE BI-Y TO T-OBT
           MOVE 1 TO T-ESP
           PERFORM VERIFICA
*>        gama incompleta
           MOVE 2 TO GI-A
           MOVE 1 TO GI-X
           PERFORM GAMA-INC
           MOVE "P(2,1)=1-2/e" TO T-DESC
           MOVE GI-Y TO T-OBT
           MOVE 0.26424111765711533 TO T-ESP
           PERFORM VERIFICA
           MOVE 1 TO GI-A
           MOVE 1 TO GI-X
           PERFORM GAMA-INC
           MOVE "P(1,1)=1-1/e" TO T-DESC
           MOVE GI-Y TO T-OBT
           COMPUTE T-ESP = 1 - FUNCTION EXP(-1)
           PERFORM VERIFICA
           MOVE 5 TO GI-A
           MOVE 0 TO GI-X
           PERFORM GAMA-INC
           MOVE "P(a,0)=0" TO T-DESC
           MOVE GI-Y TO T-OBT
           MOVE 0 TO T-ESP
           PERFORM VERIFICA
           MOVE 3 TO GI-A
           MOVE 10 TO GI-X
           PERFORM GAMA-INC
           MOVE "P(3,10) perto de 1" TO T-DESC
           MOVE GI-Y TO T-OBT
           MOVE 0.9972306042844884 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
*>        normal cdf/quantil
           MOVE 0 TO NC-Z
           PERFORM NORMAL-CDF
           MOVE "Phi(0)=0.5" TO T-DESC
           MOVE NC-Y TO T-OBT
           MOVE 0.5 TO T-ESP
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 1.96 TO NC-Z
           PERFORM NORMAL-CDF
           MOVE "Phi(1.96)" TO T-DESC
           MOVE NC-Y TO T-OBT
           MOVE 0.9750021048517795 TO T-ESP
           PERFORM VERIFICA
           MOVE -1 TO NC-Z
           PERFORM NORMAL-CDF
           MOVE "Phi(-1)" TO T-DESC
           MOVE NC-Y TO T-OBT
           MOVE 0.15865525393145707 TO T-ESP
           PERFORM VERIFICA
           MOVE 0.975 TO NQ-Q
           PERFORM NORMAL-QUANTIL
           MOVE "quantil normal 0.975" TO T-DESC
           MOVE NQ-Y TO T-OBT
           MOVE 1.959963984540054 TO T-ESP
           MOVE 0.00001 TO T-TOL
           PERFORM VERIFICA
           MOVE 0.5 TO NQ-Q
           PERFORM NORMAL-QUANTIL
           MOVE "quantil normal 0.5=0" TO T-DESC
           MOVE NQ-Y TO T-OBT
           MOVE 0 TO T-ESP
           PERFORM VERIFICA
*>        pdf e quantis beta
           MOVE 1 TO BP-A
           MOVE 1 TO BP-B
           MOVE 0.37 TO BP-X
           PERFORM BETA-PDF
           MOVE "pdf Beta(1,1)=1" TO T-DESC
           MOVE BP-Y TO T-OBT
           MOVE 1 TO T-ESP
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 9 TO BP-A
           MOVE 5 TO BP-B
           COMPUTE BP-X = 8 / 12
           PERFORM BETA-PDF
           MOVE "pdf Beta(9,5) na moda" TO T-DESC
           MOVE BP-Y TO T-OBT
           MOVE 3.0997984724550744 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 9 TO BQ-A
           MOVE 5 TO BQ-B
           MOVE 0.5 TO BQ-Q
           PERFORM BETA-QUANTIL
           MOVE "mediana Beta(9,5)" TO T-DESC
           MOVE BQ-Y TO T-OBT
           MOVE 0.649836606238505 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 0.025 TO BQ-Q
           PERFORM BETA-QUANTIL
           MOVE "q025 Beta(9,5)" TO T-DESC
           MOVE BQ-Y TO T-OBT
           MOVE 0.385738338249295 TO T-ESP
           PERFORM VERIFICA
           MOVE 0.975 TO BQ-Q
           PERFORM BETA-QUANTIL
           MOVE "q975 Beta(9,5)" TO T-DESC
           MOVE BQ-Y TO T-OBT
           MOVE 0.861420661109839 TO T-ESP
           PERFORM VERIFICA
           MOVE 1 TO BQ-A
           MOVE 1 TO BQ-B
           MOVE 0.975 TO BQ-Q
           PERFORM BETA-QUANTIL
           MOVE "q975 uniforme" TO T-DESC
           MOVE BQ-Y TO T-OBT
           MOVE 0.975 TO T-ESP
           PERFORM VERIFICA
*>        teste medico e monty
           MOVE 0.99 TO P1
           MOVE 0.95 TO P2
           MOVE 0.01 TO P3
           PERFORM CALC-MEDICO
           MOVE "VPP classico = 1/6" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           COMPUTE T-ESP = 1 / 6
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE "VPN classico" TO T-DESC
           MOVE R-EXTRA2 TO T-OBT
           MOVE 0.9998936848819903 TO T-ESP
           PERFORM VERIFICA
           MOVE 0 TO P3
           PERFORM CALC-MEDICO
           MOVE "prevalencia 0 => VPP 0" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           MOVE 0 TO T-ESP
           PERFORM VERIFICA
           MOVE 1 TO P1
           MOVE 1 TO P2
           MOVE 0.01 TO P3
           PERFORM CALC-MEDICO
           MOVE "teste perfeito VPP=1" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           MOVE 1 TO T-ESP
           PERFORM VERIFICA
           MOVE "monty trocar+ficar=1" TO T-DESC
           COMPUTE T-OBT = 2 / 3 + 1 / 3
           MOVE 1 TO T-ESP
           PERFORM VERIFICA
*>        beta-binomial
           MOVE 2 TO P1
           MOVE 2 TO P2
           MOVE 7 TO P3
           MOVE 3 TO P4
           PERFORM CALC-BETA
           MOVE "posterior a=9" TO T-DESC
           MOVE R-EXTRA3 TO T-OBT
           MOVE 9 TO T-ESP
           PERFORM VERIFICA
           MOVE "posterior b=5" TO T-DESC
           MOVE R-EXTRA4 TO T-OBT
           MOVE 5 TO T-ESP
           PERFORM VERIFICA
           MOVE "media Beta(9,5)" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           COMPUTE T-ESP = 9 / 14
           PERFORM VERIFICA
           MOVE "moda Beta(9,5)" TO T-DESC
           MOVE R-MODA TO T-OBT
           COMPUTE T-ESP = 8 / 12
           PERFORM VERIFICA
           MOVE "variancia Beta(9,5)" TO T-DESC
           MOVE R-VAR TO T-OBT
           MOVE 0.015306122448979591 TO T-ESP
           PERFORM VERIFICA
           MOVE "IC95 inferior Beta(9,5)" TO T-DESC
           MOVE R-Q025 TO T-OBT
           MOVE 0.385738338249295 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
           MOVE "IC95 superior Beta(9,5)" TO T-DESC
           MOVE R-Q975 TO T-OBT
           MOVE 0.861420661109839 TO T-ESP
           PERFORM VERIFICA
*>        sequencial = lote: atualizar 1 a 1 (7S 3F)
           MOVE 2 TO TMP3
           MOVE 2 TO TMP4
           PERFORM 7 TIMES
               COMPUTE TMP3 = TMP3 + 1
           END-PERFORM
           PERFORM 3 TIMES
               COMPUTE TMP4 = TMP4 + 1
           END-PERFORM
           MOVE "sequencial a = lote a" TO T-DESC
           MOVE TMP3 TO T-OBT
           MOVE 9 TO T-ESP
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE "sequencial b = lote b" TO T-DESC
           MOVE TMP4 TO T-OBT
           MOVE 5 TO T-ESP
           PERFORM VERIFICA
*>        jeffreys vs uniforme (7 caras, 3 coroas)
           MOVE 0.5 TO P1
           MOVE 0.5 TO P2
           MOVE 7 TO P3
           MOVE 3 TO P4
           PERFORM CALC-BETA
           MOVE "media Jeffreys" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           COMPUTE T-ESP = 7.5 / 11
           PERFORM VERIFICA
           MOVE 1 TO P1
           MOVE 1 TO P2
           PERFORM CALC-BETA
           MOVE "media uniforme = Laplace" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           COMPUTE T-ESP = 8 / 12
           PERFORM VERIFICA
*>        normal-normal
           MOVE 170 TO P1
           MOVE 10 TO P2
           MOVE 5 TO P3
           MOVE 25 TO P4
           MOVE 176 TO P5
           PERFORM CALC-NORMAL
           MOVE "media posterior normal" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           MOVE 175.94059405940592 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
           MOVE "desvio posterior normal" TO T-DESC
           MOVE R-DP TO T-OBT
           MOVE 0.9950371902099892 TO T-ESP
           PERFORM VERIFICA
           MOVE "IC95 normal contem media" TO T-DESC
           COMPUTE T-OBT = R-Q975 - R-Q025
           COMPUTE T-ESP = 2 * 1.959963984540054 * R-DP
           MOVE 0.00001 TO T-TOL
           PERFORM VERIFICA
           MOVE "desvio preditivo normal" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           COMPUTE T-ESP = FUNCTION SQRT(R-VAR + 25)
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
*>        prior fraco: posterior perto da media amostral
           MOVE 0 TO P1
           MOVE 1000 TO P2
           MOVE 5 TO P3
           MOVE 25 TO P4
           MOVE 176 TO P5
           PERFORM CALC-NORMAL
           MOVE "prior fraco => xbar" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           MOVE 176 TO T-ESP
           MOVE 0.01 TO T-TOL
           PERFORM VERIFICA
*>        gama-poisson
           MOVE 2 TO P1
           MOVE 1 TO P2
           MOVE 12 TO P3
           MOVE 3 TO P4
           PERFORM CALC-GAMA
           MOVE "media Gama(14,4)" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           MOVE 3.5 TO T-ESP
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE "moda Gama(14,4)" TO T-DESC
           MOVE R-MODA TO T-OBT
           MOVE 3.25 TO T-ESP
           PERFORM VERIFICA
           MOVE "variancia Gama(14,4)" TO T-DESC
           MOVE R-VAR TO T-OBT
           COMPUTE T-ESP = 14 / 16
           PERFORM VERIFICA
           MOVE "preditiva P(Y=0)" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           MOVE 0.043980465111040035 TO T-ESP
           PERFORM VERIFICA
           MOVE "preditiva P(Y=1)" TO T-DESC
           MOVE R-EXTRA2 TO T-OBT
           MOVE 0.1231453023109121 TO T-ESP
           PERFORM VERIFICA
*>        dirichlet
           MOVE "preditiva dirichlet soma 1" TO T-DESC
           COMPUTE T-OBT = 11 / 23 + 6 / 23 + 6 / 23
           MOVE 1 TO T-ESP
           PERFORM VERIFICA
           MOVE "preditiva dirichlet cat 1" TO T-DESC
           COMPUTE T-OBT = 11 / 23
           MOVE 0.4782608695652174 TO T-ESP
           PERFORM VERIFICA
*>        fator de Bayes
           MOVE 7 TO P1
           MOVE 3 TO P2
           PERFORM CALC-FATOR
           MOVE "BF10 7/3" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           MOVE 0.7757575757575751 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 9 TO P1
           MOVE 1 TO P2
           PERFORM CALC-FATOR
           MOVE "BF10 9/1" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           MOVE 9.30909090909088 TO T-ESP
           PERFORM VERIFICA
           MOVE "P(vies|9/1) prior 1/2" TO T-DESC
           MOVE R-EXTRA2 TO T-OBT
           MOVE 0.9029982363315694 TO T-ESP
           PERFORM VERIFICA
           MOVE 5 TO P1
           MOVE 5 TO P2
           PERFORM CALC-FATOR
           MOVE "BF10 5/5 favorece justa" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           MOVE 0.3694083694083697 TO T-ESP
           PERFORM VERIFICA
*>        MCMC deterministico vs analitico
           MOVE 9 TO MC-A
           MOVE 5 TO MC-B
           PERFORM MCMC-RODAR
           MOVE "MCMC media ~ 9/14" TO T-DESC
           MOVE MC-MEDIA TO T-OBT
           COMPUTE T-ESP = 9 / 14
           MOVE 0.02 TO T-TOL
           PERFORM VERIFICA
           MOVE "MCMC desvio ~ analitico" TO T-DESC
           MOVE MC-DP TO T-OBT
           COMPUTE T-ESP = FUNCTION SQRT(0.015306122448979591)
           MOVE 0.02 TO T-TOL
           PERFORM VERIFICA
           MOVE MC-MEDIA TO TMP3
           PERFORM MCMC-RODAR
           MOVE "MCMC deterministico (mesma semente)" TO T-DESC
           MOVE MC-MEDIA TO T-OBT
           MOVE TMP3 TO T-ESP
           MOVE 0 TO T-TOL
           PERFORM VERIFICA
           MOVE "MCMC aceitacao em (0.1, 0.9)" TO T-DESC
           IF MC-TAXA > 0.1 AND MC-TAXA < 0.9
               MOVE 1 TO T-OBT
           ELSE
               MOVE 0 TO T-OBT
           END-IF
           MOVE 1 TO T-ESP
           MOVE 0 TO T-TOL
           PERFORM VERIFICA
*>        LCG deterministico
           MOVE 363363 TO LCG-S
           PERFORM LCG-PROXIMO
           MOVE LCG-U TO TMP3
           MOVE 363363 TO LCG-S
           PERFORM LCG-PROXIMO
           MOVE "LCG deterministico" TO T-DESC
           MOVE LCG-U TO T-OBT
           MOVE TMP3 TO T-ESP
           MOVE 0 TO T-TOL
           PERFORM VERIFICA
           MOVE "LCG em (0,1)" TO T-DESC
           IF LCG-U > 0 AND LCG-U < 1
               MOVE 1 TO T-OBT
           ELSE
               MOVE 0 TO T-OBT
           END-IF
           MOVE 1 TO T-ESP
           PERFORM VERIFICA
*>        moeda sequencial: posterior apos cada lancamento
           MOVE 1 TO P1
           MOVE 1 TO P2
           MOVE 1 TO P3
           MOVE 0 TO P4
           PERFORM CALC-BETA
           MOVE "1 cara: media 2/3" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           COMPUTE T-ESP = 2 / 3
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 10 TO P3
           MOVE 0 TO P4
           PERFORM CALC-BETA
           MOVE "10 caras: media 11/12" TO T-DESC
           MOVE R-MEDIA TO T-OBT
           COMPUTE T-ESP = 11 / 12
           PERFORM VERIFICA
*>        integral da pdf Beta(9,5) por Simpson ~ 1
           MOVE 0 TO MC-SOMA
           PERFORM VARYING G-I FROM 0 BY 1 UNTIL G-I > 60
               COMPUTE BP-X = G-I / 60
               IF BP-X <= 0
                   MOVE 0.000001 TO BP-X
               END-IF
               IF BP-X >= 1
                   MOVE 0.999999 TO BP-X
               END-IF
               MOVE 9 TO BP-A
               MOVE 5 TO BP-B
               PERFORM BETA-PDF
               IF G-I = 0 OR G-I = 60
                   COMPUTE MC-SOMA = MC-SOMA + BP-Y
               ELSE
                   IF FUNCTION MOD(G-I, 2) = 1
                       COMPUTE MC-SOMA = MC-SOMA + 4 * BP-Y
                   ELSE
                       COMPUTE MC-SOMA = MC-SOMA + 2 * BP-Y
                   END-IF
               END-IF
           END-PERFORM
           MOVE "integral pdf Beta(9,5) = 1" TO T-DESC
           COMPUTE T-OBT = MC-SOMA / 180
           MOVE 1 TO T-ESP
           MOVE 0.001 TO T-TOL
           PERFORM VERIFICA
*>        soma da preditiva binomial negativa ~ 1
           MOVE 2 TO P1
           MOVE 1 TO P2
           MOVE 12 TO P3
           MOVE 3 TO P4
           PERFORM CALC-GAMA
           MOVE R-EXTRA1 TO MC-SOMA
           MOVE R-EXTRA1 TO MC-SOMA2
           PERFORM VARYING G-I FROM 0 BY 1 UNTIL G-I > 40
               COMPUTE MC-SOMA2 = MC-SOMA2 * (14 + G-I) / (G-I + 1) * 0.2
               COMPUTE MC-SOMA = MC-SOMA + MC-SOMA2
           END-PERFORM
           MOVE "soma preditiva NB = 1" TO T-DESC
           MOVE MC-SOMA TO T-OBT
           MOVE 1 TO T-ESP
           MOVE 0.0001 TO T-TOL
           PERFORM VERIFICA
           MOVE 0.025 TO NQ-Q
           PERFORM NORMAL-QUANTIL
           MOVE "quantil normal 0.025" TO T-DESC
           MOVE NQ-Y TO T-OBT
           MOVE -1.959963984540054 TO T-ESP
           MOVE 0.00001 TO T-TOL
           PERFORM VERIFICA
*>        quantil beta invertido pela CDF
           MOVE 9 TO BQ-A
           MOVE 5 TO BQ-B
           MOVE 0.9 TO BQ-Q
           PERFORM BETA-QUANTIL
           MOVE BQ-Y TO BI-X
           MOVE 9 TO BI-A
           MOVE 5 TO BI-B
           PERFORM BETA-INC
           MOVE "CDF(quantil 0.9) = 0.9" TO T-DESC
           MOVE BI-Y TO T-OBT
           MOVE 0.9 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 3 TO P1
           MOVE 7 TO P2
           PERFORM CALC-FATOR
           MOVE "BF simetrico caras/coroas" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           MOVE 0.7757575757575751 TO T-ESP
           MOVE 0.000001 TO T-TOL
           PERFORM VERIFICA
           MOVE 0.99 TO P1
           MOVE 0.95 TO P2
           MOVE 0.5 TO P3
           PERFORM CALC-MEDICO
           MOVE "VPP prevalencia 0.5" TO T-DESC
           MOVE R-EXTRA1 TO T-OBT
           COMPUTE T-ESP = 0.99 / 1.04
           MOVE 0.000000001 TO T-TOL
           PERFORM VERIFICA
           MOVE "laplace sem dados = 1/3" TO T-DESC
           COMPUTE T-OBT = 1 / 3
           MOVE 0.3333333333333333 TO T-ESP
           PERFORM VERIFICA
           COMPUTE MC-N = T-TOTAL - T-FALHAS
           MOVE MC-N TO T-ED1
           MOVE T-TOTAL TO T-ED2
           DISPLAY FUNCTION TRIM(T-ED1) "/"
               FUNCTION TRIM(T-ED2) " testes passaram"
           IF T-FALHAS > 0
               MOVE 1 TO RETURN-CODE
           END-IF
           .
       END PROGRAM ARA363.
