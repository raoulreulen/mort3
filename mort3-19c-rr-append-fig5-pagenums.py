import sys
from docx import Document
from docx.shared import Inches
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
src, dst, img1, img2 = sys.argv[1:5]
doc = Document(src)
# page numbers: centred PAGE field in the footer of every section
for sec in doc.sections:
    sec.footer.is_linked_to_previous = False
    p = sec.footer.paragraphs[0] if sec.footer.paragraphs else sec.footer.add_paragraph()
    for r in list(p.runs): r._r.getparent().remove(r._r)
    p.alignment = WD_ALIGN_PARAGRAPH.CENTER
    run = p.add_run()
    for tag, txt in (("begin", None), ("instr", " PAGE "), ("separate", None), ("text", "1"), ("end", None)):
        if tag == "instr":
            el = OxmlElement("w:instrText"); el.set(qn("xml:space"), "preserve"); el.text = txt
        elif tag == "text":
            el = OxmlElement("w:t"); el.text = txt
        else:
            el = OxmlElement("w:fldChar"); el.set(qn("w:fldCharType"), tag)
        run._r.append(el)
# Figure 5 at the end (inside the final landscape section)
cap = ("Figure 5. Survival from age 20 and cumulative incidence of death by cause, stacked, for 5-year survivors alive at age 20: "
       "(A) all survivors, men and women; (B) by childhood cancer type. The area of each coloured band between age 20 and 80 is the "
       "number of years lost to that cause (Table 5); the dashed line is the survival of the general population of England and Wales "
       "(2022 period rates) with the same sex mix, so the area between it and the survivors' curve is the excess years lost (Table 4). "
       "Aalen-Johansen estimates with delayed entry; each curve is drawn only while at least 25 survivors remain at risk.")
doc.add_page_break()
doc.add_paragraph(cap, style="Heading 2")
p = doc.add_paragraph(); p.alignment = WD_ALIGN_PARAGRAPH.CENTER; p.add_run().add_picture(img1, width=Inches(9.2))
p = doc.add_paragraph(); p.alignment = WD_ALIGN_PARAGRAPH.CENTER; p.add_run().add_picture(img2, width=Inches(8.4))
doc.save(dst)
print("saved", dst)
