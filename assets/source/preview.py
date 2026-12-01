import cairosvg, io
from PIL import Image, ImageDraw, ImageFont
S="out/svg"
def r(n,w,h=None): return Image.open(io.BytesIO(cairosvg.svg2png(url=f"{S}/{n}",output_width=w,output_height=h))).convert("RGBA")
def lk(n,h): 
    import re; s=open(f"{S}/{n}").read(); m=re.search(r'viewBox="[-\d.]+ [-\d.]+ ([\d.]+) ([\d.]+)"',s); w,hh=float(m[1]),float(m[2]); return r(n,round(w*h/hh),h)
W,H=1600,980
im=Image.new("RGBA",(W,H),"#F5F6F8"); d=ImageDraw.Draw(im)
d.rectangle([800,0,W,560],fill="#141821")
lab=ImageFont.truetype("/usr/share/fonts/opentype/inter/Inter-Medium.otf",17)
def put(x,y,img): im.alpha_composite(img,(int(x),int(y)))
put(60,60,lk("lockup-light.svg",128)); put(860,60,lk("lockup-dark.svg",128))
put(60,240,lk("lockup-plain-light.svg",80))
put(860,240,lk("lockup-plain-dark.svg",80))
put(60,370,r("atom-ink.svg",160)); put(250,370,r("badge-color.svg",160)); put(440,370,r("icon-tile.svg",160)); put(630,370,r("icon-color.svg",130))
put(860,350,lk("lockup-stacked-dark.svg",190)); put(1110,370,r("atom-silver.svg",160)); put(1300,370,r("atom-white-medium.svg",120))
d.text((60,535),"atom · badge · tile · app icon",fill="#5A6272",font=lab)
d.text((1110,535),"silver · white",fill="#9AA2B0",font=lab)
# size ladder
y=610; d.text((60,y),"Size ladder (actual pixels): 16 · 32 · 48 use the simplified mark, 64 drops the Ag label, 128+ is the full 2·8·18·18·1 model",fill="#3A4150",font=lab)
x=60; y=650
for n in ["icon-tile","icon-color","atom-ink"]:
    for s in [16,32,48,64,128]:
        f=f"{n}-small.svg" if s<=48 else (f"{n}-medium.svg" if s==64 else f"{n}.svg")
        put(x,y+128-s,r(f,s)); x+=s+18
    x+=40
y=820
d.text((60,y),"Wordmark: Inter Display SemiBold (SIL Open Font License 1.1), outlined. Main keeps the short ı / tall l; plain is SILVER.",fill="#3A4150",font=lab)
put(60,860,lk("wordmark-ink.svg",70)); put(560,860,lk("wordmark-plain-ink.svg",70))
put(1060,860,r("lockup-stacked-light.svg",None, None) .resize((0,0)) if False else lk("lockup-stacked-light.svg",100))
im.convert("RGB").save("out/kit-preview.png",optimize=True)
