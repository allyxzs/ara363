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
