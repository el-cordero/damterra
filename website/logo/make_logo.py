"""Draws the hex logos and icons of damterra and damterrastudio from a small synthetic valley.

Run from the main folder of the repository:  python3 website/logo/make_logo.py
Needs numpy, scipy, shapely, contourpy, fonttools, brotli, cairosvg and Pillow.
"""
import io, os
from PIL import Image
import numpy as np, contourpy, cairosvg
from shapely.geometry import Polygon, LineString
from shapely.ops import unary_union
from shapely import affinity
from scipy.interpolate import CubicSpline
from fontTools.ttLib import TTFont
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.varLib import instancer
W,H=519.615,600.; cx=W/2
hexa=Polygon([(cx,0),(W,150),(W,450),(cx,600),(0,450),(0,150)])
xs=np.arange(-20,541,2.); ys=np.arange(-20,621,2.); X,Y=np.meshgrid(xs,ys)
def channel(pts,z0,z1,k):
    p=np.array(pts,float); t=np.linspace(0,1,len(p)); s=np.linspace(0,1,220)
    q=np.c_[CubicSpline(t,p[:,0])(s),CubicSpline(t,p[:,1])(s)]
    z=z0+(z1-z0)*s; best=np.full(X.shape,1e9)
    for (a,b),c in zip(q,z):
        d=np.hypot(X-a,Y-b); best=np.minimum(best,c+k*(np.sqrt(d*d+14**2)-14))
    return best
PALE,BLUE,ORANGE="#f4f2ec","#2f95d6","#ee6331"
FONT="damterra/vignettes/archivo.woff2"
def write(o,word,weight,width,base):
    f=instancer.instantiateVariableFont(TTFont(FONT),{"wght":weight,"wdth":100}); gs=f.getGlyphSet(); cm=f.getBestCmap()
    adv=[gs[cm[ord(c)]].width for c in word]; s=width/sum(adv); x=cx-width/2
    p=SVGPathPen(gs,ntos=lambda v:f"{v:.1f}")
    for c,a in zip(word,adv): gs[cm[ord(c)]].draw(TransformPen(p,(s,0,0,-s,x,base))); x+=a*s
    o.append(f'<path fill="{PALE}" d="{p.getCommands()}"/>')
def draw(studio=False,name=True,shift=0,river=5,edge=9):
    main=[(-60,170),(40,214),(120,254),(200,226),(290,246),(375,250),(450,274),(580,262)]
    zs=[channel(main[::-1],14,72,.56),
        channel([(150,246),(166,195),(140,140),(160,70),(150,10)],42,82,.62),
        channel([(275,240),(285,180),(325,125),(320,40)],34,84,.62),
        channel([(225,232),(212,290),(245,345),(225,430)],38,84,.62),
        channel([(105,250),(92,300),(110,350),(70,430)],46,86,.62)]
    Z=-3*np.log(sum(np.exp(-z/3) for z in zs))
    # The icons have no name, so the valley moves to the middle.
    Z=np.roll(Z,int(shift/2),axis=0) if shift else Z
    main=[(a,b+shift) for a,b in main]
    gen=contourpy.contour_generator(xs,ys,Z,fill_type="OuterOffset")
    def band(lo,hi):
        ps,of=gen.filled(lo,hi); out=[]
        for p,o in zip(ps,of):
            r=[p[o[i]:o[i+1]] for i in range(len(o)-1)]; out.append(Polygon(r[0],r[1:]).buffer(0))
        return unary_union(out).intersection(hexa)
    def d(g):
        g=g.simplify(.3)
        gs=[g] if g.geom_type=="Polygon" else [q for q in getattr(g,"geoms",[]) if q.geom_type=="Polygon"]
        return "".join("M"+"L".join(f"{x:.1f} {y:.1f}" for x,y in list(r.coords)[:-1])+"Z" for q in gs for r in [q.exterior,*q.interiors])
    LEVEL=63; xd=372
    ground=["#1b2126","#22292e","#2a3238","#323b41","#3b454b","#454f56","#505a61"]
    water=[("#5cb8ea",LEVEL),("#2f95d6",LEVEL-11),("#1a72b4",LEVEL-21)]
    o=[f'<path fill="{ground[0]}" d="{d(hexa)}"/>']
    for i,c in enumerate(ground[1:]): o.append(f'<path fill="{c}" d="{d(band(34+i*19,1e4))}"/>')
    # river above and below the reservoir
    q=np.array(main,float); t=np.linspace(0,1,len(q)); u=np.linspace(0,1,200)
    r=np.c_[CubicSpline(t,q[:,0])(u),CubicSpline(t,q[:,1])(u)]
    o.append(f'<path fill="#5cb8ea" d="{d(LineString(r).buffer(river).intersection(hexa))}"/>')
    side=Polygon([(-9,-9),(xd,-9),(xd,H),(-9,H)])
    for c,l in water:
        g=band(-1e4,l).intersection(side)
        g=max(g.geoms,key=lambda a:a.area) if g.geom_type!="Polygon" else g
        g=g.buffer(-3).buffer(7).buffer(-4).intersection(side)
        if l==LEVEL: _,y0,_,y1=g.intersection(Polygon([(xd-5,0),(xd,0),(xd,H),(xd-5,H)])).bounds
        o.append(f'<path fill="{c}" d="{d(g)}"/>')
    # dam in plan: crest, and a downstream face widest at the valley floor
    y0-=13;y1+=13;m=(y0+y1)/2
    o.append(f'<path fill="#a9b1b4" d="M{xd} {y0:.1f}L{xd+38} {m-20:.1f}V{m+20:.1f}L{xd} {y1:.1f}Z"/>')
    o.append(f'<path fill="{ORANGE if studio else PALE}" d="M{xd-7} {y0:.1f}H{xd+7}V{y1:.1f}H{xd-7}Z"/>')
    if studio: # the vertices that the application lets you drag
        for y,r in ((y0,19),(m,14),(y1,19)):
            o.append(f'<circle cx="{xd}" cy="{y:.1f}" r="{r}" fill="#fff" stroke="{ORANGE}" stroke-width="{8 if r>15 else 7}"/>')
    if name:
        write(o,"damterra",700,352,446 if studio else 458)
        if studio: write(o,"studio",380,158,500)
    if not name: # icons show the reservoir larger
        o=['<clipPath id="h"><path d="'+d(hexa)+'"/></clipPath><g clip-path="url(#h)"><g transform="translate(-52 -84) scale(1.28)">']+o+["</g></g>"]
    inner=affinity.scale(hexa,1-2*edge/W,1-2*edge/W,origin=(cx,300))
    o.append(f'<path fill="{ORANGE if studio else BLUE}" fill-rule="evenodd" d="{d(hexa.difference(inner))}"/>')
    label="damterra studio" if studio else "damterra"
    return f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {W} {H}" role="img" aria-label="{label}"><title>{label}</title>'+"".join(o)+"</svg>\n"

def save(path,svg):
    os.makedirs(os.path.dirname(path),exist_ok=True)
    if path.endswith(".svg"): open(path,"w").write(svg)
    else: # 64 colours keep the packages small
        png=cairosvg.svg2png(bytestring=svg.encode(),output_width=520,output_height=600)
        Image.open(io.BytesIO(png)).quantize(64,method=Image.Quantize.FASTOCTREE).save(path,optimize=True)
engine,studio=draw(),draw(studio=True)
icon=dict(name=False,shift=46,river=8,edge=20)
save("damterra/man/figures/logo.png",engine); save("website/logo/damterra.svg",engine)
save("damterrastudio/man/figures/logo.png",studio); save("website/logo/damterrastudio.svg",studio)
save("website/images/icon.svg",draw(**icon)); save("damterrastudio/inst/www/icon.svg",draw(studio=True,**icon))
