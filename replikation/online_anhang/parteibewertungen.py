"""S11, S17 und S23 aus den aggregierten Parteibewertungen des Schritts rq3-05."""
import csv
from functools import lru_cache
from pathlib import Path
from reportlab.lib.colors import HexColor
from reportlab.lib.pagesizes import A4, landscape
from reportlab.pdfbase.pdfmetrics import stringWidth
from verteilungsbalken import REG, BOLD

ROOT = Path(__file__).resolve().parent.parent
TABLES = Path("outputs/descriptives/06_00_DESCRIPTIVE_PARTY_PROFILES_ALL_CASES_v16")
W,H = landscape(A4)
LEFT,RIGHT = 30,W-30
INK, SUB, LINK, RULE = "#182B36", "#445B63", "#175E63", "#B9C8C8"
GREEN, GRAY, ORANGE, GOLD, DARKBLUE, SKY = "#007E5B","#617585","#C54E0B","#AF6C00","#0067A3","#2386AF"
ORDER = {
  "DEU_2021": ("Deutschland",11, "SPD GRUENE FDP CDU CSU LINKE AFD".split(), [
      (GREEN, ["anti-populistische","Pragmatiker"]),
      (ORANGE, ["exklusionistisch geneigte","Populisten"]),
      (GRAY, ["pragmatisch geneigte","Grauzone"])]),
  "AUT_2017": ("Österreich",17,"OEVP SPOE NEOS PILZ FPOE GRUENE".split(),[
      (GRAY, ["exklusionistisch und","anti-elitär geneigte","Grauzone"]),
      (SKY, ["anti-anti-elitäre","Minimalpragmatiker"]),
      (DARKBLUE, ["anti-exklusionistische","Minimalpragmatiker"]),
      (GOLD, ["anti-elitäre und","exklusionistische","Minimalpragmatiker"])]),
  "GRC_2019": ("Griechenland",23, "ND SYRIZA KINAL KKE MERA25 ELLINIKI".split(),[
      (GREEN, ["Pragmatisten"]),
      (GRAY, ["populistisch geneigte","Grauzone"]),
      (GOLD, ["exklusionistisch geneigte und","anti-pragmatische Populisten"])])
}

NUMBERS = {spec[1]: study for study, spec in ORDER.items()}
PARTIES = {"AFD":"AfD", "GRUENE":"Grüne", "LINKE":"Die Linke", "SPOE":"SPÖ", "OEVP":"ÖVP",
           "FPOE":"FPÖ", "ELLINIKI":"Elliniki Lysi", "MERA25":"MeRA25", "PILZ":"Liste Pilz"}


def source(study):
    return TABLES / study / "demographic_weighted/tables/03_party_likes_all_assignment_methods.csv"


@lru_cache(maxsize=3)
def read_data(study, aggregates=None):
    """Je Partei und Profil zwei gewichtete Mittelwerte und eine gemeinsame Fallbasis."""
    path = (aggregates / f"Parteibewertungen_{study}.csv" if aggregates is not None
            else ROOT / source(study))
    _, _, parties, profiles = ORDER[study]
    expected = {(study, k+1, party) for k in range(len(profiles)) for party in parties}
    values = {}
    with path.open(encoding="utf-8-sig", newline="") as stream:
        for r in csv.DictReader(stream):
            k, party = int(r["class"]), r["party_short"]
            key = study, k, party
            if (r["study"] != study or key not in expected or r["weight_mode"] != "demographic_weighted"
                    or r["profile"].replace("exklusionistisch neigende Populisten", "exklusionistisch geneigte Populisten")
                    != " ".join(profiles[k-1][1])):
                raise ValueError(f"Unerwartete Profil- oder Parteibezeichnung in {path}: {key}")
            metric, count = {"posterior": ("Posterior", "n_positiv"), "hard": ("Hart", "n_hart")}[r["assignment_method"]]
            entry = values.setdefault(key, {"Partei": PARTIES.get(party, party)})
            if metric in entry or not 0 <= float(r["mean"]) <= 10 or int(r["n_unweighted"]) <= 0:
                raise ValueError(f"Doppelter oder ungültiger Mittelwert in {path}: {key}")
            entry[metric] = float(r["mean"])
            entry[count] = int(r["n_unweighted"])
    if set(values) != expected or any(not {"Hart","Posterior"}.issubset(v) for v in values.values()):
        raise ValueError(f"Es fehlen Angaben in {path}")
    for party in parties:
        rows = [values[study, k+1, party] for k in range(len(profiles))]
        # Die harten Gruppen sind disjunkt. Posteriore Fallzahlen dürfen nicht addiert werden.
        total = sum(row["n_hart"] for row in rows)
        for row in rows:
            if row["n_positiv"] > total:
                raise ValueError(f"Fallzahl zu hoch in {path}: {party}")
            row["n_gueltig_Land"] = total
    return values


def txt(c,x,y,label,size=11,font=REG,col=INK,anchor='left',maxwidth=None):
    span=stringWidth(label,font,size)
    if maxwidth is not None: assert span <= maxwidth,(label,span,maxwidth)
    xpos=x-span*{'left':0,'center':.5,'right':1}[anchor]
    assert xpos>=LEFT-.2 and xpos+span<=RIGHT+.2,(label,xpos,span)
    c.setFillColor(HexColor(col)); c.setFont(font,size)
    c.drawString(xpos,H-y,label)
    return span

def line(c,x,y,x2,y2,col=RULE,sw=.6):
    c.setStrokeColor(HexColor(col)); c.setLineWidth(sw); c.line(x,H-y,x2,H-y2)

def marker(c,x,y,col,hard):
    c.setLineWidth(1.75); c.setStrokeColor(HexColor(col))
    c.setFillColor(HexColor(col if hard else '#FFFFFF'))
    if hard:
        c.circle(x,H-y,4.35,fill=1,stroke=0)
    else:
        p=c.beginPath()
        p.moveTo(x,H-y+4.4); p.lineTo(x+4.4,H-y); p.lineTo(x,H-y-4.4); p.lineTo(x-4.4,H-y)
        p.close(); c.drawPath(p,fill=1,stroke=1)

def draw_ratings(c, study, *, aggregates=None, navigation=True):
    """Vektorgrafik einschließlich Länderauswahl, bei PNGs ohne Navigation."""
    values = read_data(study, aggregates)
    targets = []
    c.saveState()
    country,n,parties,profiles=ORDER[study]
    c.setPageSize((W,H))
    txt(c,LEFT,26,f'Abbildung S{n}',11,BOLD,LINK)
    txt(c,146,26,f'{country} {study[-4:]}   ·   Kapitel 9',10,REG,SUB)
    cursor=RIGHT
    for other,(land,num,_,_) in (reversed(list(ORDER.items())) if navigation else ()):
        current=(other==study)
        span=txt(c,cursor,28,f'{land}  S{num}',10,BOLD if current else REG,INK if current else LINK,'right')
        if current:
            line(c,cursor-span,33,cursor,33,LINK,1.4)
        else:
            targets.append(((cursor-span-3,H-34,cursor+3,H-14),num))
        cursor-=span+20
    txt(c,LEFT,52,'Mittlere Parteibewertungen nach Demokratieprofil',20,BOLD)
    line(c,LEFT,65,RIGHT,65,LINK,1)
    marker(c,LEFT+5,82,INK,True)
    txt(c,LEFT+16,86,'Harte Zuordnung',11.5,BOLD)
    marker(c,LEFT+141,82,INK,False)
    txt(c,LEFT+153,86,'Posteriore Gewichtung',11.5)
    txt(c,RIGHT,86,'0 = sehr negative Bewertung     ·     10 = sehr positive Bewertung',10.7,REG,SUB,'right')
    start=LEFT+85
    gap=13 if len(profiles)==4 else 17
    width=(RIGHT-start-(len(profiles)-1)*gap)/len(profiles)
    gridtop,gridbottom=167,511
    pitch=(gridbottom-gridtop)/len(parties)
    txt(c,LEFT,133,'Partei',12.3,BOLD)
    txt(c,LEFT,151,'Gültige Angaben',9.8,REG,SUB)
    for j,key in enumerate(parties):
        yr=gridtop+(j+.5)*pitch
        row=values[study,1,key]
        txt(c,LEFT,yr-2,row["Partei"],12.6,BOLD,maxwidth=80)
        txt(c,LEFT,yr+13,'n = '+format(int(row['n_gueltig_Land']),',').replace(',','.'),10,REG,SUB)
        if j: line(c,LEFT,yr-pitch/2,RIGHT,yr-pitch/2,'#D6E0E2',.55)
    line(c,LEFT,gridtop,RIGHT,gridtop)
    line(c,LEFT,gridbottom,RIGHT,gridbottom)
    for k,(color,labels) in enumerate(profiles,1):
        xl=start+(k-1)*(width+gap)
        xr=xl+width
        line(c,xl,101,xr,101,color,2.4)
        sz=11.6 if len(profiles)==4 else 12.35
        for line_num,s in enumerate(labels):
            txt(c,(xl+xr)/2,128+(line_num-(len(labels)-1)/2)*13.2,s,sz,BOLD,INK,'center',width-1)
        def x(v): return xl+5+(width-45)*v/10
        for tick in range(0,11,2):
            pos=x(tick)
            line(c,pos,gridtop,pos,gridbottom,'#D8E1E3',.57)
            txt(c,pos,162,str(tick),10,REG,SUB,'center')
        txt(c,xr-1,162,'Mittel',9.8,BOLD,SUB,'right')
        for j,key in enumerate(parties):
            row=values[study,k,key]
            yr=gridtop+(j+.5)*pitch
            for is_hard,metric in [(True,'Hart'),(False,'Posterior')]:
                value=row[metric]
                y=yr+(-8.6 if is_hard else 8.6)
                marker(c,x(value),y,color,is_hard)
                txt(c,xr-1,y+4.05,f'{value:.2f}'.replace('.',','),11.9,
                    BOLD if is_hard else REG,INK if is_hard else SUB,'right')
    txt(c,LEFT,533,'Bei harter Zuordnung zählt die Bewertung einer Person nur für das Profil mit der höchsten Zugehörigkeitswahrscheinlichkeit.',10.6)
    txt(c,LEFT,549,'Bei posteriorer Gewichtung geht dieselbe Bewertung anteilig in jedes Profil ein, entsprechend der jeweiligen Wahrscheinlichkeit.',10.6)

    txt(c,LEFT,564,'CSES 5   ·   Beide Mittelwerte sind demografisch gewichtet. Das n gibt je Partei die ungewichtete Zahl gültiger Bewertungen im Land an.',9.8,REG,SUB)
    c.restoreState()
    return targets
