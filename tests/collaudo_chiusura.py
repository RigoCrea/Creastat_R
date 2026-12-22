# ===========================================================================
#  tests/collaudo_chiusura.py
#  The warning before closing the program and the Exit button (since
#  17/12/2026), tested in a real browser: the test starts CreaStat locally
#  and opens it in Edge without windows (DevTools protocol), like the
#  screenshots of the guide.
#
#     1. without having touched the page, reloading it asks nothing (browser
#        rule: there is nothing to lose);
#     2. after a click, reloading the page makes the browser warning appear;
#        answering Cancel leaves the page as it was;
#     3. closing the tab makes the warning appear; with Cancel it stays open;
#     4. the e-mail link does not make the warning appear;
#     5. downloading a file (the Excel of SAVE) does not make it appear;
#     6. the language change reloads the page without warning, to English
#        and back, and takes back the active file;
#     7. after the language change the warning is still there;
#     8. confirming the warning the page reloads;
#     9. with the user agent of the Electron programs (the RStudio and
#        Positron windows) there is no warning;
#    10. inside another page (as in the RStudio Viewer) there is no warning;
#    11. Exit asks for confirmation; Cancel leaves the program open and
#        connected;
#    12. Exit confirmed: no browser warning, the page says that the program
#        is closed (or closes itself) and the R process ends;
#    13. program stopped from outside (as with Stop in RStudio): no warning;
#    14. no JavaScript error in the pages (a message handler rejected by
#        Shiny, for example, shows up here).
#
#  The language file is in a temporary folder: the test does not touch the
#  choice saved in the program folder. Edge and R are needed.
#
#  Usage:   python -I tests/collaudo_chiusura.py  <program folder>
# ===========================================================================
import base64
import glob
import json
import os
import shutil
import socket
import struct
import subprocess
import sys
import tempfile
import time
import urllib.request

EDGE = r'C:\Program Files (x86)\Microsoft\Edge\Application\msedge.exe'
RSCRIPT = r'C:\Program Files\R\R-4.5.1\bin\Rscript.exe'


def porta_libera():
    s = socket.socket()
    s.bind(('127.0.0.1', 0))
    p = s.getsockname()[1]
    s.close()
    return p


# --------------------------------------------------------------- websocket ---
class WebSocket:
    """Minimal websocket client (text only), with timed waits."""

    def __init__(self, url):
        hostport, percorso = url[len('ws://'):].split('/', 1)
        host, porta = hostport.split(':')
        self.s = socket.create_connection((host, int(porta)), timeout=60)
        chiave = base64.b64encode(os.urandom(16)).decode()
        self.s.sendall((f'GET /{percorso} HTTP/1.1\r\nHost: {hostport}\r\nUpgrade: websocket\r\n'
                        f'Connection: Upgrade\r\nSec-WebSocket-Key: {chiave}\r\n'
                        'Sec-WebSocket-Version: 13\r\n\r\n').encode())
        risposta = b''
        while b'\r\n\r\n' not in risposta:
            risposta += self.s.recv(4096)
        testa, resto = risposta.split(b'\r\n\r\n', 1)
        if b' 101 ' not in testa.split(b'\r\n')[0]:
            raise RuntimeError(testa.decode(errors='replace'))
        self.buf = bytearray(resto)

    def invia(self, testo):
        dati = testo.encode()
        n = len(dati)
        testa = bytearray([0x81])
        if n < 126:
            testa.append(0x80 | n)
        elif n < 65536:
            testa.append(0x80 | 126); testa += struct.pack('>H', n)
        else:
            testa.append(0x80 | 127); testa += struct.pack('>Q', n)
        maschera = os.urandom(4)
        testa += maschera
        self.s.sendall(bytes(testa) + bytes(b ^ maschera[i % 4] for i, b in enumerate(dati)))

    def _frame(self):
        """Removes a whole frame from the buffer, if it is all there already."""
        b = self.buf
        if len(b) < 2:
            return None
        n, i = b[1] & 0x7f, 2
        if n == 126:
            if len(b) < 4:
                return None
            n, i = struct.unpack('>H', bytes(b[2:4]))[0], 4
        elif n == 127:
            if len(b) < 10:
                return None
            n, i = struct.unpack('>Q', bytes(b[2:10]))[0], 10
        if b[1] & 0x80:
            i += 4
        if len(b) < i + n:
            return None
        op, fin, dati = b[0] & 0x0f, bool(b[0] & 0x80), bytes(b[i:i + n])
        del b[:i + n]
        return op, fin, dati

    def ricevi(self, attesa=120):
        """The next message; None if nothing arrives within `attesa` seconds."""
        fine = time.time() + attesa
        parti = []
        while True:
            f = self._frame()
            if f is None:
                resto = fine - time.time()
                if resto <= 0 and not parti:
                    return None
                self.s.settimeout(max(resto, 0.05) if not parti else 30)
                try:
                    pezzo = self.s.recv(1 << 20)
                except socket.timeout:
                    continue
                if not pezzo:
                    raise ConnectionError('websocket chiuso')
                self.buf += pezzo
                continue
            op, fin, dati = f
            if op == 8:
                raise ConnectionError('websocket chiuso dal browser')
            if op in (9, 10):
                continue
            parti.append(dati)
            if fin:
                return b''.join(parti).decode()


# --------------------------------------------------------------- DevTools ---
class Pagina:
    def __init__(self, url):
        self.ws = WebSocket(url)
        self.n = 0
        self.eventi = []

    def manda(self, metodo, **param):
        self.n += 1
        self.ws.invia(json.dumps({'id': self.n, 'method': metodo, 'params': param}))
        return self.n

    def cdp(self, metodo, **param):
        mid = self.manda(metodo, **param)
        while True:
            t = self.ws.ricevi(120)
            if t is None:
                raise TimeoutError(metodo)
            m = json.loads(t)
            if m.get('id') == mid:
                if 'error' in m:
                    raise RuntimeError(f'{metodo}: {m["error"]}')
                return m.get('result', {})
            if 'method' in m:
                self.eventi.append(m)

    def raccogli(self, secondi):
        """Stores the events that arrive within `secondi`."""
        fine = time.time() + secondi
        while True:
            resto = fine - time.time()
            if resto <= 0:
                return
            t = self.ws.ricevi(resto)
            if t is None:
                return
            m = json.loads(t)
            if 'method' in m:
                self.eventi.append(m)

    def finestre(self):
        """The browser dialogs that have appeared so far (then the list is emptied)."""
        d = [e['params'] for e in self.eventi if e['method'] == 'Page.javascriptDialogOpening']
        self.eventi = [e for e in self.eventi if e['method'] != 'Page.javascriptDialogOpening']
        return d

    def chiusa(self):
        return any(e['method'] in ('Inspector.detached', 'Target.targetDestroyed')
                   for e in self.eventi)

    def errori_js(self):
        """The unhandled JavaScript errors in the pages loaded so far."""
        out = []
        for e in self.eventi:
            if e['method'] == 'Runtime.exceptionThrown':
                d = e['params']['exceptionDetails']
                out.append((d.get('exception') or {}).get('description') or d.get('text', ''))
        return out

    def js(self, espr):
        r = self.cdp('Runtime.evaluate', expression=espr, returnByValue=True, awaitPromise=True)
        if 'exceptionDetails' in r:
            raise RuntimeError('JS: ' + str(r['exceptionDetails'].get('text')) + ' ' + espr[:120])
        return r['result'].get('value')

    def attendi(self, cond, tempo=90, msg=''):
        fine = time.time() + tempo
        while time.time() < fine:
            try:
                if self.js(cond):
                    return
            except (RuntimeError, TimeoutError):
                pass
            time.sleep(0.3)
        raise TimeoutError('attesa scaduta: ' + (msg or cond))

    def pronta(self, tempo=120):
        """Page loaded, Shiny connected and idle, first results from the server
        arrived (the active file bar is filled in)."""
        self.attendi("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected()"
                     " && document.querySelector('#filebar')"
                     " && document.querySelector('#filebar').textContent.trim().length > 0"
                     " && !document.documentElement.classList.contains('shiny-busy'))", tempo)
        time.sleep(1.0)

    def clic(self, selettore, cornice=None, tempo=30):
        """Real mouse click in the centre of the element (counts as using the page).
        With `cornice` (selector of an iframe) the element is inside the iframe."""
        doc = 'document' if not cornice else \
            f"document.querySelector({json.dumps(cornice)}).contentDocument"
        off = '[0,0]' if not cornice else \
            (f"(function(){{var r=document.querySelector({json.dumps(cornice)})"
             ".getBoundingClientRect(); return [r.left, r.top];})()")
        fine = time.time() + tempo
        while True:
            r = self.js(f"(function(){{var e={doc}.querySelector({json.dumps(selettore)});"
                        "if(!e || !e.offsetParent) return null; e.scrollIntoView({block:'center'});"
                        f"var r=e.getBoundingClientRect(), o={off};"
                        "return [o[0]+r.left+r.width/2, o[1]+r.top+r.height/2, r.width, r.height];})()")
            if r and r[2] and r[3]:
                break
            if time.time() > fine:
                raise RuntimeError('elemento non visibile: ' + selettore)
            time.sleep(0.3)
        x, y = r[0], r[1]
        self.cdp('Input.dispatchMouseEvent', type='mouseMoved', x=x, y=y)
        self.cdp('Input.dispatchMouseEvent', type='mousePressed', x=x, y=y, button='left', clickCount=1)
        self.cdp('Input.dispatchMouseEvent', type='mouseReleased', x=x, y=y, button='left', clickCount=1)

    def ricarica_dopo(self, chi='location'):
        """Makes the page (or the iframe) reload from the page itself, a moment later:
        the browser dialog, if any, blocks the page until it is answered."""
        self.js(f"setTimeout(function(){{ {chi}.reload(); }}, 50); true")


riuscite = 0
fallite = 0


def prova(descr, esito):
    global riuscite, fallite
    esito = bool(esito)
    print(f'{descr:<78} {"ok" if esito else "NON RIUSCITO"}', flush=True)
    if esito:
        riuscite += 1
    else:
        fallite += 1


def aspetta_http(url, tempo=180):
    fine = time.time() + tempo
    while time.time() < fine:
        try:
            with urllib.request.urlopen(url, timeout=5) as r:
                return r.read()
        except OSError:
            time.sleep(0.5)
    raise TimeoutError('non risponde: ' + url)


def chiudi(proc):
    if proc and proc.poll() is None:
        subprocess.run(['taskkill', '/T', '/F', '/PID', str(proc.pid)],
                       stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)


def avvia_app(cartella, porta, f_lingua, log):
    espr = (f"options(creastat.file_lingua = {json.dumps(f_lingua.replace(os.sep, '/'))}); "
            f"shiny::runApp({json.dumps(cartella.replace(os.sep, '/'))}, port = {porta}, "
            "launch.browser = FALSE, host = '127.0.0.1')")
    return subprocess.Popen([RSCRIPT, '-e', espr], stdout=log, stderr=subprocess.STDOUT,
                            creationflags=subprocess.CREATE_NO_WINDOW)


def pagina_nuova(browser, porta_cdp):
    t = browser.cdp('Target.createTarget', url='about:blank')['targetId']
    elenco = json.loads(aspetta_http(f'http://127.0.0.1:{porta_cdp}/json/list', 30))
    b = next(x for x in elenco if x.get('id') == t)
    p = Pagina(b['webSocketDebuggerUrl'])
    p.cdp('Page.enable')
    p.cdp('Runtime.enable')
    p.cdp('Emulation.setDeviceMetricsOverride', width=1280, height=1000, deviceScaleFactor=1,
          mobile=False)
    return p


def main():
    cartella = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else os.getcwd())
    tmp = tempfile.mkdtemp(prefix='creastat_chiusura_')
    profilo = os.path.join(tmp, 'edge')
    scaricati = os.path.join(tmp, 'scaricati')
    os.makedirs(scaricati)
    f_lingua = os.path.join(tmp, 'lingua.txt')
    f_csv = os.path.join(tmp, 'PROVA_CHIUSURA.csv')
    with open(f_csv, 'w', encoding='utf-8') as f:
        f.write('Ripetizione,Genotipo,Resa\n')
        for r in (1, 2):
            for g in range(1, 9):
                f.write(f'{r},{g},{5 + (g * 7 + r * 3) % 10 / 4:.2f}\n')
    porta_app, porta_cdp = porta_libera(), porta_libera()
    url = f'http://127.0.0.1:{porta_app}/'
    log = open(os.path.join(tmp, 'app.log'), 'w')
    app = edge = None
    try:
        app = avvia_app(cartella, porta_app, f_lingua, log)
        aspetta_http(url, 240)
        edge = subprocess.Popen([EDGE, '--headless=new', f'--remote-debugging-port={porta_cdp}',
                                 f'--user-data-dir={profilo}', '--no-first-run',
                                 '--no-default-browser-check', '--disable-gpu',
                                 '--disable-extensions', 'about:blank'],
                                stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        info = json.loads(aspetta_http(f'http://127.0.0.1:{porta_cdp}/json/version', 60))
        browser = Pagina(info['webSocketDebuggerUrl'])
        # the downloads go to the temporary folder, not to the user's one
        browser.cdp('Browser.setDownloadBehavior', behavior='allow', downloadPath=scaricati)
        p = pagina_nuova(browser, porta_cdp)
        ua = p.js('navigator.userAgent')

        # --- 1. without having touched the page ----------------------------------
        p.cdp('Page.navigate', url=url)
        p.pronta()
        p.js('window.__segno = 1; true')
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        for _ in d:
            p.cdp('Page.handleJavaScriptDialog', accept=True)
        p.pronta()
        prova("1. senza aver toccato la pagina: ricaricarla non chiede niente",
              not d and p.js('window.__segno === undefined'))

        # --- 2. after a click, reloading asks for confirmation ---------------------
        p.clic('.msbar h4')
        p.js('window.__segno = 2; true')
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        if d:
            p.cdp('Page.handleJavaScriptDialog', accept=False)
        time.sleep(1.5)
        prova("2. dopo un clic: ricaricare fa comparire l'avviso, Annulla lascia la pagina",
              len(d) == 1 and d[0].get('type') == 'beforeunload' and p.js('window.__segno') == 2)

        # --- 3. closing the tab asks for confirmation ------------------------------
        p.manda('Page.close')
        p.raccogli(3)
        d = p.finestre()
        if d:
            p.cdp('Page.handleJavaScriptDialog', accept=False)
        time.sleep(1.0)
        prova("3. chiudere la scheda fa comparire l'avviso, con Annulla resta aperta",
              len(d) == 1 and d[0].get('type') == 'beforeunload' and not p.chiusa()
              and p.js('window.__segno') == 2)

        # --- 4. the e-mail link ------------------------------------------------------
        # the click is real, but the link is not followed (the computer's mail
        # program is not opened); right after, the page reloads, as some browsers
        # do with e-mail links
        p.js("document.querySelector('a[href^=mailto]').addEventListener('click',"
             " function (e) { e.preventDefault(); }); true")
        p.clic('a[href^=mailto]')
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        for _ in d:
            p.cdp('Page.handleJavaScriptDialog', accept=True)
        p.pronta()
        prova("4. il collegamento della posta non fa comparire l'avviso",
              not d and p.js('window.__segno === undefined'))

        # --- 5. downloading a file --------------------------------------------------
        p.clic('#go_files')
        p.attendi("!!document.querySelector('#f_upload')")
        radice = p.cdp('DOM.getDocument', depth=1)['root']['nodeId']
        nodo = p.cdp('DOM.querySelector', nodeId=radice, selector='#f_upload')['nodeId']
        p.cdp('DOM.setFileInputFiles', files=[f_csv], nodeId=nodo)
        p.attendi("document.querySelector('#filebar').textContent.indexOf('PROVA_CHIUSURA') >= 0",
                  60, 'file aperto')
        p.clic('#nav_home')
        p.attendi("!!(document.querySelector('#go_export') && document.querySelector('#go_export').offsetParent)")
        p.clic('#go_export')
        p.attendi("!!(document.querySelector('#ex_xlsx') && document.querySelector('#ex_xlsx').offsetParent"
                  " && !document.querySelector('#ex_xlsx').classList.contains('disabled'))", 60)
        p.js('window.__segno = 5; true')
        p.clic('#ex_xlsx')
        p.raccogli(4)
        d = p.finestre()
        for _ in d:
            p.cdp('Page.handleJavaScriptDialog', accept=False)
        fine = time.time() + 30
        file_scaricati = []
        while time.time() < fine:
            file_scaricati = [f for f in glob.glob(os.path.join(scaricati, '*'))
                              if not f.endswith('.crdownload')]
            if file_scaricati:
                break
            time.sleep(0.5)
        prova("5. scaricare l'Excel di SALVA non fa comparire l'avviso (file scaricato)",
              not d and p.js('window.__segno') == 5 and
              any(f.lower().endswith('.xlsx') for f in file_scaricati))

        # --- 6. language change -------------------------------------------------------
        esiti = []
        for lingua, menu in (('en', 'Main menu'), ('it', 'Menu principale')):
            p.clic(f'#lingua_{lingua}')
            p.raccogli(3)
            d = p.finestre()
            for _ in d:
                p.cdp('Page.handleJavaScriptDialog', accept=True)
            p.attendi(f"!!document.querySelector('#lingua_{lingua}.active')"
                      " && window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected()", 120)
            p.pronta()
            voce = p.js("document.querySelector('#nav_home').textContent.trim()")
            barra = p.js("document.querySelector('#filebar').textContent")
            esito = not d and voce == menu and 'PROVA_CHIUSURA' in barra
            if not esito:
                print(f'      ({lingua}: finestre {d}, menu {voce!r}, barra {barra[:80]!r})')
            esiti.append(esito)
        prova("6. cambio di lingua (in inglese e ritorno): niente avviso, il file resta",
              all(esiti) and len(esiti) == 2)

        # --- 7. after the language change the warning is still there -----------------
        p.clic('.msbar h4')
        p.js('window.__segno = 7; true')
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        if d:
            p.cdp('Page.handleJavaScriptDialog', accept=False)
        time.sleep(1.0)
        prova("7. dopo il cambio di lingua l'avviso c'e' ancora",
              len(d) == 1 and p.js('window.__segno') == 7)

        # --- 8. confirming the warning the page reloads -------------------------------
        # (with the user agent of an Electron program, for the next check)
        p.cdp('Emulation.setUserAgentOverride', userAgent=ua + ' Electron/35.0.0')
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        if d:
            p.cdp('Page.handleJavaScriptDialog', accept=True)
        p.pronta()
        prova("8. confermando l'avviso la pagina si ricarica",
              len(d) == 1 and p.js('window.__segno === undefined'))

        # --- 9. RStudio and Positron windows (Electron) ----------------------------------
        p.clic('.msbar h4')
        p.js('window.__segno = 9; true')
        elettrone = p.js("navigator.userAgent.indexOf('Electron/') >= 0")
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        for _ in d:
            p.cdp('Page.handleJavaScriptDialog', accept=True)
        p.pronta()
        prova("9. nelle finestre di RStudio e Positron (Electron) l'avviso non c'e'",
              elettrone and not d and p.js('window.__segno === undefined'))
        p.cdp('Emulation.setUserAgentOverride', userAgent=ua)
        p.ricarica_dopo()
        p.raccogli(2)
        for _ in p.finestre():
            p.cdp('Page.handleJavaScriptDialog', accept=True)
        p.pronta()

        # --- 10. inside another page (RStudio Viewer) ------------------------------------
        p.js("var f = document.createElement('iframe'); f.id = 'cornice_prova'; f.src = '/';"
             " f.style.cssText = 'position:fixed;left:0;top:0;width:1200px;height:900px;"
             "z-index:99999;background:#fff;border:0'; document.body.appendChild(f); true")
        p.attendi("(function(){ var w = document.querySelector('#cornice_prova').contentWindow;"
                  " return !!(w.Shiny && w.Shiny.shinyapp && w.Shiny.shinyapp.isConnected()"
                  " && w.document.querySelector('#go_files')); })()", 120)
        time.sleep(1.0)
        p.clic('.msbar h4', cornice='#cornice_prova')
        p.js("document.querySelector('#cornice_prova').contentWindow.__segno = 10; true")
        p.ricarica_dopo("document.querySelector('#cornice_prova').contentWindow.location")
        p.raccogli(3)
        d = p.finestre()
        for _ in d:
            p.cdp('Page.handleJavaScriptDialog', accept=True)
        # the new page arrives when the server has built the interface
        try:
            p.attendi("(function(){ var w = document.querySelector('#cornice_prova').contentWindow;"
                      " return w.__segno === undefined && !!(w.Shiny && w.Shiny.shinyapp"
                      " && w.Shiny.shinyapp.isConnected()); })()", 90)
            ricaricata = True
        except TimeoutError:
            ricaricata = False
        if d or not ricaricata:
            print(f'      (finestre {d}, iframe ricaricato: {ricaricata})')
        prova("10. dentro un'altra pagina (come nel Viewer di RStudio) l'avviso non c'e'",
              not d and ricaricata)
        p.js("document.querySelector('#cornice_prova').remove(); true")
        time.sleep(1.0)

        # --- 11. Exit and Cancel -----------------------------------------------------------
        p.clic('#app_esci')
        p.attendi("!!document.querySelector('#shiny-modal') &&"
                  " document.querySelector('#shiny-modal').textContent.indexOf('Chiudere il programma?') >= 0",
                  30)
        time.sleep(0.8)
        p.clic('#shiny-modal .modal-footer button[data-dismiss], '
               '#shiny-modal .modal-footer button[data-bs-dismiss]')
        p.attendi("!document.querySelector('#shiny-modal') ||"
                  " !document.querySelector('#shiny-modal').offsetParent", 30)
        collegato = p.js("Shiny.shinyapp.isConnected()")
        p.js('window.__segno = 11; true')
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        if d:
            p.cdp('Page.handleJavaScriptDialog', accept=False)
        time.sleep(1.0)
        prova("11. Esci chiede conferma; Annulla lascia il programma aperto e collegato",
              collegato and app.poll() is None and len(d) == 1 and p.js('window.__segno') == 11)

        # --- 12. Exit confirmed ----------------------------------------------------------------
        p.clic('#app_esci')
        p.attendi("!!document.querySelector('#app_esci_ok') &&"
                  " !!document.querySelector('#app_esci_ok').offsetParent", 30)
        time.sleep(0.8)
        p.clic('#app_esci_ok')
        # the page closes by itself if the browser allows it (window.close)
        chiusa_da_sola = False
        try:
            p.raccogli(5)
        except ConnectionError:
            chiusa_da_sola = True
        chiusa_da_sola = chiusa_da_sola or p.chiusa()
        d = p.finestre()
        try:
            uscita_r = app.wait(timeout=30)
        except subprocess.TimeoutExpired:
            uscita_r = None
        if chiusa_da_sola:
            scheda = 'chiusa da sola'
        else:
            try:
                testo = p.js("(document.querySelector('.csr-chiuso-avviso') || {}).textContent || ''")
                # only the notice is left: the top bar and the rest are not visible
                visibile = p.js("document.body.classList.contains('csr-chiuso')"
                                " && document.querySelector('.msbar').getClientRects().length === 0"
                                " && document.querySelector('.csr-chiuso-avviso').getClientRects().length > 0")
                scheda = 'avviso' if (visibile and testo.startswith('CreaStat') and 'chiuso' in testo) \
                    else f'altro ({testo[:40]!r})'
            except ConnectionError:
                scheda = 'chiusa da sola'
            except (RuntimeError, TimeoutError) as err:
                scheda = 'errore: ' + str(err)[:60]
            if scheda == 'avviso':
                # now the tab closes without warning
                try:
                    p.manda('Page.close')
                    p.raccogli(3)
                except ConnectionError:
                    pass
                d += p.finestre()
        prova("12. Esci confermato: niente avviso, la pagina dice che e' chiuso, R finisce",
              not d and scheda in ('chiusa da sola', 'avviso') and uscita_r == 0)
        print(f'      (pagina: {scheda}; uscita di R: {uscita_r})')
        errori = p.errori_js()

        # --- 13. program stopped from outside ------------------------------------------------
        app = avvia_app(cartella, porta_app, f_lingua, log)
        aspetta_http(url, 240)
        p = pagina_nuova(browser, porta_cdp)
        p.cdp('Page.navigate', url=url)
        p.pronta()
        p.clic('.msbar h4')
        chiudi(app)
        p.attendi("!Shiny.shinyapp.isConnected()", 30, 'scollegato')
        p.ricarica_dopo()
        p.raccogli(3)
        d = p.finestre()
        for _ in d:
            p.cdp('Page.handleJavaScriptDialog', accept=True)
        prova("13. programma fermato da fuori (Stop in RStudio): niente avviso", not d)

        # --- 14. no JavaScript error ------------------------------------------------------------
        errori += p.errori_js()
        for er in errori[:5]:
            print('      errore:', er.replace('\n', ' ')[:160])
        prova("14. nessun errore di JavaScript nelle pagine del programma", not errori)
    finally:
        chiudi(edge)
        chiudi(app)
        log.close()
        time.sleep(1.0)
        shutil.rmtree(tmp, ignore_errors=True)
    print(f'\nChiusura: {riuscite + fallite} prove, {fallite} non riuscite')
    if fallite:
        sys.exit(1)


if __name__ == '__main__':
    main()
