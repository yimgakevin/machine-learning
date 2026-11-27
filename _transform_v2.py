import io
import re
import subprocess
import sys

RSCRIPT = "C:/Program Files/R/R-4.5.2/bin/Rscript.exe"
ENV = {"PATH": ""}


def r_parse_ok(path):
    r = subprocess.run(
        [RSCRIPT, "-e", f"invisible(parse('{path}')); cat('PARSEOK')"],
        capture_output=True, text=True, env={"R_HOME": ""}, timeout=120,
        errors="replace")
    return "PARSEOK" in (r.stdout + r.stderr), r.stdout + r.stderr


files = ["R/mod_tes.R", "R/mod_tes_kpis_avances.R",
         "R/mod_longitudinales.R", "R/mod_transversales.R"]

for fp in files:
    with io.open(fp, encoding="utf-8") as f:
        src = f.read()

    n_ren = src.count("bs4Dash::renderbs4ValueBox({")
    src = src.replace("bs4Dash::renderbs4ValueBox({", "shiny::renderUI({")

    n_box = src.count("bs4Dash::bs4ValueBox(")
    src = src.replace("bs4Dash::bs4ValueBox(", "kpi_box(")

    src, c1 = re.subn(
        r'bs4Dash::bs4ValueBoxOutput\(ns\("([a-zA-Z_0-9]+)",\s*width = \d+\)',
        r'shiny::uiOutput(ns("\1"))', src)
    src, c2 = re.subn(
        r'bs4Dash::bs4ValueBoxOutput\(ns\("([a-zA-Z_0-9]+)"\)',
        r'shiny::uiOutput(ns("\1"))', src)

    with io.open(fp, "w", encoding="utf-8", newline="\n") as f:
        f.write(src)

    ok, err = r_parse_ok(fp)
    print(f"{fp}: {n_ren} renderUI, {n_box} kpi_box, {c1 + c2} slots → "
          f"{'OK' if ok else 'PARSE FAIL: ' + err[-200:]}")
