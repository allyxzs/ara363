#!/usr/bin/env python3
"""Despachante web do ARA 363 (só 127.0.0.1): o COBOL não traz
sockets; página, gráfico e API são calculados pelo núcleo COBOL
(bin/ara363), aqui só validamos parâmetros e entregamos respostas."""
import os, subprocess, sys
from http.server import BaseHTTPRequestHandler, HTTPServer
from urllib.parse import urlparse, parse_qs

RAIZ = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
# rota -> (comando, [(parâmetro, padrão, mínimo, máximo)], tipo)
ROTAS = {
    "/": ("pagina", [], "text/html; charset=utf-8"),
    "/api/grafico.svg": ("grafico", [], "image/svg+xml; charset=utf-8"),
    "/api/beta": ("api-beta",
                  [("a", 2, 0.01, 1000), ("b", 2, 0.01, 1000),
                   ("s", 7, 0, 100000), ("f", 3, 0, 100000)],
                  "application/json; charset=utf-8"),
    "/api/medico": ("api-medico",
                    [("sens", 0.99, 0, 1), ("espec", 0.95, 0, 1),
                     ("prev", 0.01, 0, 1)],
                    "application/json; charset=utf-8"),
    "/api/fator": ("api-fator",
                   [("caras", 9, 0, 10000), ("coroas", 1, 0, 10000)],
                   "application/json; charset=utf-8"),
    "/api/normal": ("api-normal",
                    [("mu0", 170, -1e6, 1e6), ("tau", 10, 0.001, 1e6),
                     ("sigma", 5, 0.001, 1e6), ("n", 25, 1, 1000000),
                     ("xbar", 176, -1e6, 1e6)],
                    "application/json; charset=utf-8"),
}


def nucleo(*args):
    r = subprocess.run([os.path.join(RAIZ, "bin", "ara363"), *args],
                       capture_output=True, text=True, encoding="utf-8")
    return r.stdout


class Pasta(BaseHTTPRequestHandler):
    def responder(self, codigo, tipo, corpo):
        dados = corpo.encode("utf-8")
        self.send_response(codigo)
        self.send_header("Content-Type", tipo)
        self.send_header("Content-Length", str(len(dados)))
        self.end_headers()
        self.wfile.write(dados)

    def erro(self, codigo, mensagem):
        self.responder(codigo, "application/json; charset=utf-8",
                       '{"erro":"%s"}\n' % mensagem)

    def do_GET(self):
        url = urlparse(self.path)
        if url.path not in ROTAS:
            return self.erro(404, "rota não encontrada: " + url.path)
        comando, params, tipo = ROTAS[url.path]
        qs = parse_qs(url.query)
        args = []
        for nome, padrao, minimo, maximo in params:
            bruto = qs.get(nome, [None])[0]
            try:
                valor = padrao if bruto is None else float(bruto)
            except ValueError:
                valor = None
            if valor is None or not (minimo <= valor <= maximo):
                return self.erro(
                    400, "parâmetro %s fora do intervalo [%s, %s]"
                    % (nome, minimo, maximo))
            args.append(repr(valor))
        self.responder(200, tipo, nucleo(comando, *args))

    def nao_get(self):
        self.erro(405, "método não permitido")

    do_POST = do_PUT = do_DELETE = do_PATCH = nao_get

    def log_message(self, *args):
        pass


if __name__ == "__main__":
    porta = int(sys.argv[1]) if len(sys.argv) > 1 else 3630
    print("ARA 363 ouvindo em http://127.0.0.1:%d/ (Ctrl+C para parar)" % porta)
    HTTPServer(("127.0.0.1", porta), Pasta).serve_forever()
