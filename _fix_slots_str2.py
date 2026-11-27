import io

for fp in ["R/mod_tes.R", "R/mod_tes_kpis_avances.R",
           "R/mod_longitudinales.R", "R/mod_transversales.R"]:
    with io.open(fp, encoding="utf-8") as f:
        lines = f.readlines()

    for i, l in enumerate(lines):
        if "uiOutput(ns(" in l and "width = " in l:
            pre, rest = l.split("uiOutput(ns(", 1)
            # rest = '"kpi_x")),   width = 2),\n'
            q1 = rest.find('"')
            q2 = rest.find('"', q1 + 1)
            inner = rest[q1 + 1:q2]
            lines[i] = (pre + 'uiOutput(ns("' + inner + '")),'
                        + ("\n" if l.endswith("\n") else ""))

    with io.open(fp, "w", encoding="utf-8", newline="\n") as f:
        f.writelines(lines)
    print(f"{fp}: slots réparés")
