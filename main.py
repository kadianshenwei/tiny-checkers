import os,json,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
def post(p,d):
 q=urllib.request.Request(U+p,data=json.dumps(d).encode(),headers={"Content-Type":"application/json"})
 return json.loads(urllib.request.urlopen(q).read())
RC=[(i//4,2*(i%4)+(i//4&1)) for i in range(32)]
NB=[]
for r,c in RC:
 l=[]
 for dr,dc in((-1,-1),(-1,1),(1,-1),(1,1)):
  nr,nc=r+dr,c+dc
  l.append(nr*4+nc//2 if 0<=nr<8 and 0<=nc<8 else -1)
 NB.append(l)
def nm(i):
 r,c=RC[i];return chr(97+c)+str(r+1)
def drs(p):
 return(0,1,2,3)if abs(p)==2 else((2,3)if p>0 else(0,1))
def jmp(bd,i,p,path,out):
 ext=0
 for d in drs(p):
  j=NB[i][d]
  if j<0:continue
  k=NB[j][d]
  if k<0 or bd[k] or bd[j]*p>=0:continue
  b2=bd[:];b2[i]=0;b2[j]=0;ext=1
  if abs(p)==1 and RC[k][0] in(0,7):
   b2[k]=2*p;out.append(path+[k])
  else:
   b2[k]=p
   if not jmp(b2,k,p,path+[k],out):out.append(path+[k])
 return ext
def caps(bd,s):
 out=[]
 for i,p in enumerate(bd):
  if p*s>0:jmp(bd,i,p,[i],out)
 return out
def moves(bd,s):
 c=caps(bd,s)
 if c:return c
 out=[]
 for i,p in enumerate(bd):
  if p*s<=0:continue
  for d in drs(p):
   j=NB[i][d]
   if j>=0 and not bd[j]:out.append([i,j])
 return out
def apply(bd,mv):
 b2=bd[:];p=b2[mv[0]];b2[mv[0]]=0;cp=0
 for a,b in zip(mv,mv[1:]):
  ra,ca=RC[a];rb,cb=RC[b]
  if abs(ra-rb)==2:
   b2[(ra+rb)//2*4+(ca+cb)//4]=0;cp=1
 b2[mv[-1]]=2*p if abs(p)==1 and RC[mv[-1]][0] in(0,7) else p
 return b2,cp
def mob(bd,s):
 n=0
 for i,p in enumerate(bd):
  if p*s<=0:continue
  for d in drs(p):
   j=NB[i][d]
   if j<0:continue
   if not bd[j]:n+=1
   elif bd[j]*p<0:
    k=NB[j][d]
    if k>=0 and not bd[k]:n+=3
 return n
def ev(bd,s):
 t=0;tot=0
 for i,p in enumerate(bd):
  if not p:continue
  tot+=1;r,c=RC[i];g=1 if p>0 else -1
  if abs(p)==1:
   v=100+(r if g>0 else 7-r)*6+6*(2<=c<=5 and 3<=r<=4)+7*(r==(0 if g>0 else 7))
  else:
   v=295+10*(2<=c<=5 and 2<=r<=5)
  t+=g*v
 t+=(mob(bd,1)-mob(bd,-1))*3
 if tot<=12:t=t*(26-tot)//14
 return t*s
TT={};ND=0;NLIM=0
class TO(Exception):pass
def tick():
 global ND;ND+=1
 if ND>=NLIM:raise TO
def qs(bd,s,nc,a,b):
 tick()
 if nc>=40:return 0
 st=ev(bd,s)
 if st>=b:return st
 if st>a:a=st
 for m in caps(bd,s):
  b2,_=apply(bd,m)
  v=-qs(b2,-s,0,-b,-a)
  if v>=b:return v
  if v>a:a=v
 return a
def srch(bd,s,nc,dp,a,b,ply):
 tick()
 if nc>=40:return 0
 if dp<=0:return qs(bd,s,nc,a,b)
 key=(tuple(bd),s)
 e=TT.get(key);tm=None
 if e:
  if e[0]>=dp:
   if e[2]==0:return e[1]
   if e[2]==1:a=max(a,e[1])
   else:b=min(b,e[1])
   if a>=b:return e[1]
  tm=e[3]
 ms=moves(bd,s)
 if not ms:return -99999+ply
 def ok(m):
  sc=9000 if tm and m==tm else 0
  for x,y in zip(m,m[1:]):
   if abs(RC[x][0]-RC[y][0])==2:sc+=40+30*abs(bd[(RC[x][0]+RC[y][0])//2*4+(RC[x][1]+RC[y][1])//4])
  if abs(bd[m[0]])==1 and RC[m[-1]][0] in(0,7):sc+=80
  return sc
 ms.sort(key=ok,reverse=True)
 best=-10**9;bm=None;a0=a
 for m in ms:
  b2,cp=apply(bd,m)
  v=-srch(b2,-s,0 if cp else nc+1,dp-1,-b,-a,ply+1)
  if v>best:best,bm=v,m
  if v>a:a=v
  if a>=b:break
 TT[key]=(dp,best,0 if a0<best<b else(1 if best>=b else 2),bm)
 return best
def choose(st):
 f=st["position"].split()
 mp={".":0,"b":1,"B":2,"w":-1,"W":-2}
 bd=[mp[ch] for ch in f[0]]
 s=1 if f[1]=="b" else -1
 nc=int(f[2])
 legal=st["legal_moves"]
 mine={}
 for m in moves(bd,s):mine["".join(nm(x) for x in m)]=m
 cand=[(t,mine[t]) for t in legal if t in mine]
 if not cand:return legal[0]
 if len(cand)==1:return cand[0][0]
 global NLIM
 cap=4000 if ND>9000000 else 10000 if ND>6000000 else 24000
 NLIM=ND+cap
 best=cand[0][0]
 try:
  dp=1
  while ND<NLIM:
   cb=None;bv=0
   for t,m in cand:
    b2,cp=apply(bd,m)
    v=-srch(b2,-s,0 if cp else nc+1,dp-1,-10**9,10**9,1)
    if cb is None or v>bv:cb,bv=t,v
   best=cb;dp+=1
 except TO:pass
 return best
def main():
 while True:
  st=post("/game",{})
  if st.get("status")=="done":return
  while st.get("status")=="your_move":
   st=post("/move",{"game":st["game"],"move":choose(st)})
if __name__=="__main__":main()
