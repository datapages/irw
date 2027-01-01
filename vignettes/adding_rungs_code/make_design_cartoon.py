# Draws vignette/adding_rungs_data/cartoon_design.html: the two designs of section "What is the second factor?" Run from the vignette folder.
import random
random.seed(4); A,B='#7b3294','#c48a00'; CW,CH,NR=20,13,6
def tx(x,y,t,sz=17,c='#555',w='normal',st='normal',an='middle'): return f'<text x="{x}" y="{y}" fill="{c}" font-size="{sz}" font-weight="{w}" font-style="{st}" text-anchor="{an}">{t}</text>'
def grid(x,y,cols):
    s=''
    for j,c in enumerate(cols):
        for i in range(NR): s+=f'<rect x="{x+j*CW+1:.1f}" y="{y+i*CH+1:.1f}" width="{CW-3}" height="{CH-3}" rx="2" fill="{c}" opacity="{random.choice([.35,.5,.65,.8,.95])}"/>'
    w=len(cols)*CW; return s+f'<rect x="{x-3}" y="{y-3}" width="{w+5}" height="{NR*CH+5}" rx="5" fill="none" stroke="#555" stroke-width="2"/>'
def arrow(x1,y1,x2,y2): return f'<path d="M{x1},{y1} Q{(x1+x2)/2+6},{(y1+y2)/2-4} {x2},{y2}" stroke="#777" stroke-width="2.5" fill="none" stroke-linecap="round" marker-end="url(#ah)"/>'
def people(x,y): 
    return ''.join(f'<circle cx="{x}" cy="{y+i*CH+4}" r="2.6" fill="#777"/><path d="M{x-4},{y+i*CH+11} q4,-6 8,0" stroke="#777" stroke-width="1.8" fill="none"/>' for i in range(NR))
def panel(title,sub,top,l1,l2,aria):
    s=f'<svg viewBox="0 0 400 372" role="img" aria-label="{aria}"><defs><marker id="ah" viewBox="0 0 10 10" refX="7" refY="5" markerWidth="5" markerHeight="5" orient="auto"><path d="M1,1 L8,5 L1,9" fill="none" stroke="#777" stroke-width="2"/></marker></defs>'
    s+=tx(200,24,title,23,'#222','bold')+tx(200,45,sub,16,'#777',st='italic')+top
    s+=arrow(140,203,104,238)+arrow(260,203,296,238)
    s+=grid(40,248,[A]*6)+grid(240,248,[A,B]*3)
    s+=tx(100,347,l1[0],18,'#222','bold')+tx(100,366,l1[1],15,'#777',st='italic')+tx(300,347,l2[0],18,'#222','bold')+tx(300,366,l2[1],15,'#777',st='italic')+tx(200,293,'vs',20,'#555','bold')
    return s+'</svg>'
t1=people(66,92)+grid(80,92,[A]*6+[B]*6)+tx(140,82,'subscale 1',17,A,'bold')+tx(260,82,'subscale 2',17,B,'bold')+tx(200,190,'one table',16)
t2=people(46,92)+grid(60,92,[A]*6)+grid(220,92,[B]*6)+tx(120,82,'table 1',17,A,'bold')+tx(280,82,'table 2',17,B,'bold')+tx(200,190,'two tables, same people',16)
h='''<style>.dz{display:grid;grid-template-columns:1fr 1fr;gap:1em 2.5em;font-family:'Patrick Hand',cursive}.dz svg{width:100%;height:auto}@media(max-width:600px){.dz{grid-template-columns:1fr;max-width:360px;margin:auto}}</style><div class="dz">'''
h+=panel('Taking scales apart','17 tables with named subscales',t1,('one subscale','6 to 12 items'),('across subscales','same number of items'),'One table whose items belong to two subscales. We compare items from one subscale with the same number of items drawn from both.')
h+=panel('Putting scales together','34 pairs of tables',t2,('one scale','6 to 12 items'),('two scales','same number, half from each'),'Two tables answered by the same people. We compare items from one table with the same number of items drawn half from each.')
open('adding_rungs_data/cartoon_design.html','w').write(h+'</div>\n')
