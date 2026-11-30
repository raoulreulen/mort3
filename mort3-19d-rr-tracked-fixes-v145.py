import sys, copy, datetime
from docx import Document
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
src, dst = sys.argv[1:3]
doc = Document(src)
AUTH = "Claude (review)"; DATE = datetime.datetime.now().strftime("%Y-%m-%dT%H:%M:%SZ")
_id = [9000]
def nid(): _id[0] += 1; return str(_id[0])
def mkrun(text, rPr, deleted=False):
    r = OxmlElement("w:r")
    if rPr is not None: r.append(copy.deepcopy(rPr))
    t = OxmlElement("w:delText" if deleted else "w:t"); t.set(qn("xml:space"), "preserve"); t.text = text; r.append(t); return r
def wrap(tag, run):
    w = OxmlElement(tag); w.set(qn("w:id"), nid()); w.set(qn("w:author"), AUTH); w.set(qn("w:date"), DATE); w.append(run); return w
def replace_span(p, old, new):
    """Replace substring old by new in paragraph p as a tracked change (common prefix/suffix left unmarked)."""
    runs = [r for r in p._p.iterchildren() if r.tag == qn("w:r")]
    full = "".join((r.find(qn("w:t")).text or "") if r.find(qn("w:t")) is not None else "" for r in runs)
    i = full.find(old)
    if i < 0: raise SystemExit("NOT FOUND: " + old[:60])
    # trim common prefix/suffix so only the changed core is marked
    a, b = old, new
    pre = 0
    while pre < min(len(a), len(b)) and a[pre] == b[pre]: pre += 1
    suf = 0
    while suf < min(len(a), len(b)) - pre and a[-1 - suf] == b[-1 - suf]: suf += 1
    core_old, core_new = a[pre:len(a) - suf], b[pre:len(b) - suf]
    i += pre; j = i + len(core_old)
    rPr = runs[0].find(qn("w:rPr"))
    before, after = full[:i], full[j:]
    for r in runs: p._p.remove(r)
    anchor = p._p.find(qn("w:pPr"))
    new_nodes = []
    if before: new_nodes.append(mkrun(before, rPr))
    if core_old: new_nodes.append(wrap("w:del", mkrun(core_old, rPr, deleted=True)))
    if core_new: new_nodes.append(wrap("w:ins", mkrun(core_new, rPr)))
    if after: new_nodes.append(mkrun(after, rPr))
    pos = list(p._p).index(anchor) + 1 if anchor is not None else 0
    for k, n in enumerate(new_nodes): p._p.insert(pos + k, n)
def para_with(prefix):
    for p in doc.paragraphs:
        if p.text.strip().startswith(prefix): return p
    raise SystemExit("no paragraph starting: " + prefix)
def ptext(p): return "".join(r.text for r in p.runs)

# I2 aims
p = para_with("Calculate life expectancy of survivors")
replace_span(p, ptext(p), "Estimate the remaining life expectancy of survivors alive at ages 20, 30, 40 and 50 and the loss in expectation of life compared with the general population of England and Wales, overall and by sex, type of childhood cancer and decade of diagnosis, including era-specific estimates by cancer type for survivors diagnosed from 1990 onwards")
p = para_with("Calculate life years lost and attribute")
replace_span(p, ptext(p), "Estimate the life years lost before age 80 by survivors alive at ages 20 to 50, compared with the general population, and attribute the years lost to specific causes of death")
# C2 rates sentence
p = para_with("All-cause death rates for England and Wales")
replace_span(p, "from 1950 to 2022. The comparison", "from 1950 to 2022 were obtained from [[AUTHOR: source of the rates, e.g. Office for National Statistics]] and supplied the expected mortality for the survival models. The comparison")
# C9a + C5 (cancer types) in the model paragraph
p = para_with("We fitted a flexible parametric relative survival model")
replace_span(p, "assumed proportional on the excess hazard scale. To estimate", "assumed proportional on the excess hazard scale. A model that allowed the effect of cancer type to vary with age did not converge; the fit of the proportional model was checked by comparing model-implied with observed deaths by attained age [[AUTHOR: supplementary table]]. To estimate")
old_end = "interaction between cancer type and decade of diagnosis."
replace_span(p, old_end, old_end + " Cancer type was grouped as leukaemia (including acute myeloid leukaemia), Hodgkin lymphoma, non-Hodgkin lymphoma, central nervous system tumour, neuroblastoma, heritable retinoblastoma, non-heritable retinoblastoma, Wilms tumour, bone sarcoma, soft tissue sarcoma and other [[AUTHOR: confirm this matches the grouping in the main manuscript, or replace with 'as defined above']].")
# C8 + C5 (causes) in the Andersen paragraph
p = para_with("To attribute the lost years to specific causes")
replace_span(p, "(see R package: lillies).", "(see R package: lillies). Causes of death were grouped as recurrence or progression of the childhood cancer, subsequent primary neoplasm, circulatory disease, respiratory disease, external causes, infection, and all other causes including the 28 deaths of unknown cause [[AUTHOR: align with the cause-of-death groups defined in the main manuscript]].")
replace_span(p, "each cause-specific cumulative incidence curve, giving", "each cause-specific cumulative incidence curve (Aalen-Johansen estimator, which treats the other causes of death as competing risks), giving")
# F2a Table 2 title
p = para_with("Table 2. Remaining life expectancy")
replace_span(p, "alive at age 20, 30, 40 or 50", "alive at age 20 or 40")
# F2b Figure 5 caption
p = para_with("Figure 5. Cumulative mortality")
t = ptext(p)
replace_span(p, t[-30:], t[-30:] + " Aalen-Johansen estimates with delayed entry; each curve is drawn only while at least 25 survivors remain at risk.")
doc.save(dst); print("saved", dst)
