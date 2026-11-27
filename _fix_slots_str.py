import io

MARK = "bs4ValueBoxOutput(ns("

for fp in ["R/mod_tes.R", "R/mod_tes_kpis_avances.R",
           "R/mod_longitudinales.R", "R/mod_transversales.R"]:
    with io.open(fp, encoding="utf-8") as f:
        lines = f.readlines()

    for i, l in enumerate(lines):
        if MARK in l:
            # Format : ... bs4ValueBoxOutput(ns("kpi_x"), width = N),\n
            # ou déjà converti : ... uiOutput(ns("kpi_x")),   width = N),\n
            pre, rest = l.split(MARK if MARK in l else "uiOutput(ns(", 1)
            marker = MARK if MARK in l else "uiOutput(ns("
            pre, rest = l.split(marker, 1)
            # rest = '"kpi_x"), width = N),\n'  ou '"kpi_x"),\n'
            inner = rest.split('"')[0]  # kpi_x
            # nouvelle ligne propre
            lines[i] = (pre + 'shiny::uiOutput(ns("' + inner + '")),'
                        + ("\n" if l.endswith("\n") else ""))
    with io.open(fp, "w", encoding="utf-8", newline="\n") as f:
        f.writelines(lines)
    print(f"{fp}: slots nettoyés")
