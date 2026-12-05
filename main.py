import json,os
from urllib.request import Request,urlopen

S=[1<<(9*(r//2)+5*(r%2)+i) for r in range(8) for i in range(4)]
F=sum(S)
C=sum(S[i] for i in (9,10,13,14,17,18,21,22))
M=[sum(S[4*r:4*r+4]) for r in range(8)]
N={chr(97+2*(i%4)+(i//4)%2)+str(i//4+1):s for i,s in enumerate(S)}
D=((4,5,-4,-5),(-4,-5,4,5))
pc=int.bit_count

def sh(x,d):
 return x<<d if d>0 else x>>-d

def jumps(s,e,v,ds,z):
 more=False
 for d in ds:
  t=sh(s,d)
  u=sh(t,d)
  if t&e and u&v:
   more=True
   if u&z:yield u,t
   else:
    for w,h in jumps(u,e^t,v^u^s^t,ds,z):yield w,h|t
 if not more:yield s,0

def moves(a,b,k,p,leaf):
 v=F^(a|b)
 ds=D[p]
 old=a&k
 z=M[7*(1-p)]
 out=[]
 xs=((v>>4&b)>>4,(v>>5&b)>>5,(v<<4&b)<<4,(v<<5&b)<<5)
 if p:xs=xs[2:]+xs[:2]
 for i,(d,x) in enumerate(zip(ds,xs)):
  x&=a if i<2 else old
  while x:
   s=x&-x
   x^=s
   t=sh(s,d)
   u=sh(t,d)
   if u&z and not s&old:out.append((s,u,t))
   else:
    for w,h in jumps(u,b^t,v^u^s^t,ds if s&old else ds[:2],0 if s&old else z):
     out.append((s,w,h|t))
 if out:return out
 xs=(v>>4,v>>5,v<<4,v<<5)
 if p:xs=xs[2:]+xs[:2]
 for i,(d,x) in enumerate(zip(ds,xs)):
  x&=a if i<2 else old
  if x and leaf:return True
  while x:
   s=x&-x
   x^=s
   out.append((s,sh(s,d),0))
 return out

def value(a,b,k,p):
 x=a&~k
 y=b&~k
 n=pc(a)+pc(b)
 dif=pc(a)-pc(b)
 if p:x,y=y,x
 f,g,h,i,j,l,m,nr=M
 advance=(9*(pc(x&f)-pc(y&nr))+2*(pc(x&h)-pc(y&l))
 +6*(pc(x&i)-pc(y&j))+12*(pc(x&j)-pc(y&i))
 +22*(pc(x&l)-pc(y&h))+38*(pc(x&m)-pc(y&g)))
 return (124-n)*dif+(61+n)*(pc(a&k)-pc(b&k))+9*(pc(a&C)-pc(b&C))+(1-2*p)*advance

class Limit(Exception):pass

def search(a,b,k,p,c,d,l,h,ply):
 global nodes
 nodes-=1
 if nodes<0:raise Limit
 if c>=40:return 0
 key=a,b,k,p,c,min(48,end-ply)
 entry=tt.get(key)
 hint=None
 if entry:
  depth,val,flag,hint=entry
  if depth>=d and (flag==0 or flag==1 and val>=h or flag==-1 and val<=l):return val
 ms=moves(a,b,k,p,d<=0 or ply>=end)
 if not ms:return -9000
 if ply>=end:return 0
 if ms is True:
  v=value(a,b,k,p)
  return (1 if v>=0 else -1)*(abs(v)*(48-c)//48)
 cap=bool(ms[0][2])
 z=M[7*(1-p)]
 killer=kill.get(ply)
 ms.sort(key=lambda m:(m==hint,pc(m[2]),bool(m[1]&z and not m[0]&k),m==killer,hist.get((p,m[0],m[1]),0)),reverse=True)
 best=-9999
 orig=l
 nd=d-1 if d>0 else 0
 for i,m in enumerate(ms):
  s,t,r=m
  kk=k&~(s|r)
  if s&k or t&z:kk|=t
  args=b^r,a^s^t,kk,1-p,0 if r else c+1
  if i:
   rd=nd-(d>=3 and i>=3 and not cap and m!=killer and c<30)
   val=-search(*args,rd,-l-1,-l,ply+1)
   if rd<nd and val>l:val=-search(*args,nd,-l-1,-l,ply+1)
   if l<val<h:val=-search(*args,nd,-h,-l,ply+1)
  else:val=-search(*args,nd,-h,-l,ply+1)
  if val>best:best,pick=val,m
  if val>l:l=val
  if l>=h:
   if not cap and d>0:
    kill[ply]=m
    j=p,s,t
    hist[j]=hist.get(j,0)+d*d
   break
 tt[key]=d,best,1 if best>=h else -1 if best<=orig else 0,pick
 return best

def choose(pos,legal,plies):
 global nodes,tt,kill,hist,end
 if len(legal)==1:return legal[0]
 board,side,c=pos.split()
 p=int(side=='w')
 a=b=k=0
 for s,ch in zip(S,board):
  if ch.lower()==side:a|=s
  elif ch!='.':b|=s
  if ch.isupper():k|=s
 key=a,b,k,p,int(c)
 tt={}
 kill={}
 hist={}
 end=400-plies
 nodes=20000
 pick=None
 try:
  for d in range(1,24):
   val=search(*key,d,-9999,9999,0)
   pick=tt[(*key,min(48,end))][3]
   if abs(val)>=9000:break
 except Limit:pass
 for m in legal:
  path=[N[m[i:i+2]] for i in range(0,len(m),2)]
  s,t=path[0],path[-1]
  r=0
  for u,v in zip(path,path[1:]):
   if abs(u.bit_length()-v.bit_length()) in (8,10):
    r|=1<<((u.bit_length()+v.bit_length())//2-1)
  if (s,t,r)==pick:return m
 return legal[0]

def post(route,data):
 with urlopen(Request(os.environ['MAKEFUN_ENV_URL']+route,json.dumps(data).encode(),{'Content-Type':'application/json'})) as f:
  return json.load(f)

if __name__=='__main__':
 while (g:=post('/game',{}))['status']!='done':
  while g['status']=='your_move':
   g=post('/move',{'game':g['game'],'move':choose(g['position'],g['legal_moves'],g['plies'])})
  print(g['game'],g['opponent'],g['outcome'],g['reason'],g['clock_left_ms'],flush=True)
