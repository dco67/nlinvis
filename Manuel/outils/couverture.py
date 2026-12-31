# Couverture : python3 outils/couverture.py images/cover.png
import numpy as np, matplotlib, sys
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.colors import LinearSegmentedColormap as LSC
from matplotlib.font_manager import FontProperties as FP
HV=FP(fname="/usr/share/fonts/truetype/lato/Lato-Heavy.ttf")
LT=FP(fname="/usr/share/fonts/truetype/lato/Lato-Light.ttf")
GI=FP(fname="/usr/share/fonts/truetype/ebgaramond/EBGaramond12-Italic.ttf")
LR=FP(fname="/usr/share/fonts/opentype/linux-libertine/LinLibertine_R.otf")
out=sys.argv[1]
# Données du signal périodique : y = 8 sin(0,75 t) + bruit
rng=np.random.default_rng(2037); t=np.linspace(0,10,60); y=8*np.sin(.75*t)+rng.normal(0,1,60)
A,W=np.meshgrid(np.linspace(0,15,400),np.linspace(.1,2,400))
S=((y[None,None,:]-A[...,None]*np.sin(W[...,None]*t[None,None,:]))**2).sum(-1)
Z=np.log10(S)
# Gauss-Newton depuis deux départs
def gn(a,w,n=12):
    P=[(a,w)]
    for _ in range(n):
        r=y-a*np.sin(w*t); J=np.c_[np.sin(w*t),a*t*np.cos(w*t)]
        d=np.linalg.solve(J.T@J,J.T@r); lam=1.0; s0=(r**2).sum()
        while lam>1/256:
            a2,w2=a+lam*d[0],w+lam*d[1]
            if ((y-a2*np.sin(w2*t))**2).sum()<s0: break
            lam/=2
        a,w=a2,w2; P.append((a,w))
    return np.array(P)
p1=gn(3.0,.58); p2=gn(9.0,1.62)
fig=plt.figure(figsize=(8.5,11),dpi=300)
ax0=fig.add_axes([0,0,1,1]); ax0.set_axis_off()
yy=np.linspace(0,1,600)[:,None]*np.ones((1,10))
ax0.imshow(yy,cmap=LSC.from_list("bg",["#2a1630","#16304a","#123B5D"]),aspect="auto",extent=[0,1,0,1],origin="lower")
ax0.set_xlim(0,1); ax0.set_ylim(0,1)
ax=fig.add_axes([0.09,0.25,0.82,0.46]); ax.set_axis_off()
cm=LSC.from_list("scr",["#0b2540","#1F6B8E","#5fb3c9","#f2d48a","#d9893b","#8e3b2e"])
cm=LSC.from_list("scr",["#7fe0f0","#5fb3c9","#9ee6c9","#f7c873","#f4a582","#b9a7f5"])
lv=np.linspace(Z.min()+.05,Z.max(),26)
ax.contour(A,W,Z,levels=lv,cmap=cm,linewidths=1.3,alpha=.9)
ax.contourf(A,W,Z,levels=[Z.min(),Z.min()+.35],colors=["#7fe0f0"],alpha=.25)
for P,c in [(p1,"#ffffff"),(p2,"#ffd27a")]:
    ax.plot(P[:,0],P[:,1],color=c,lw=2.2); ax.scatter(P[:,0],P[:,1],s=22,color=c,zorder=3)
    ax.scatter(P[0,0],P[0,1],s=110,facecolors="none",edgecolors=c,lw=2,zorder=4)
fig.text(.5,.885,"La fonction d'erreur",ha="center",va="center",color="white",fontsize=50,fontproperties=HV)
fig.text(.5,.83,"en régression non linéaire",ha="center",va="center",color="#f7c873",fontsize=33,fontproperties=GI)
ax0.plot([.33,.67],[.797,.797],color="#f7c873",lw=.9,alpha=.8)
fig.text(.5,.772,"Des résidus à l'estimation des paramètres",ha="center",va="center",color="#d8eef5",fontsize=16,fontproperties=LT)
fig.text(.5,.748,"un manuel appuyé par une application",ha="center",va="center",color="#d8eef5",fontsize=13,fontproperties=LT)
fig.text(.5,.205,"SOMME DES CARRÉS  ·  GAUSS-NEWTON  ·  LEVENBERG-MARQUARDT  ·  RÉGIONS DE CONFIANCE",ha="center",va="center",color="#a9d8e6",fontsize=10.5,fontproperties=LT)
fig.text(.5,.098,"Daniel Coulombe",ha="center",va="center",color="white",fontsize=26,fontproperties=LR)
ax0.plot([.43,.57],[.073,.073],color="#f7c873",lw=.8,alpha=.8)
fig.text(.5,.052,"2026",ha="center",va="center",color="#d8eef5",fontsize=14,fontproperties=LT)
fig.savefig(out,dpi=300)
