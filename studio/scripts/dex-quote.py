#!/usr/bin/env python3
"""Host-only integer reference quote for the DEX prototype. No network or signing."""
import argparse
import json
MAX = 10**15
Q = 10**6


def residual(a, x, y, d):
    return 4*x*y*(a*(x+y)-(a-1)*d)-d**3


def valid(c, x, y):
    if not (0 < x <= MAX and 0 < y <= MAX):
        return False
    if c[0] == 'stable':
        _, amp, sa, sb = c
        return 1 <= amp <= 10000 and 1 <= sa <= Q and 1 <= sb <= Q
    _, va, vb, lo, hi = c
    return 0 < va <= MAX and 0 < vb <= MAX and 0 < lo < hi <= 10**12 and lo*(x+va) <= (y+vb)*Q <= hi*(x+va)


def witness(c, x, y):
    if not valid(c, x, y):
        raise ValueError('Invalid curve/reserves')
    if c[0] == 'range':
        return 0
    _, a, sa, sb = c
    x, y = x*sa*Q, y*sb*Q
    lo, hi = 1, x+y
    while lo < hi:
        mid = (lo+hi)//2
        if residual(a, x, y, mid) <= 0:
            hi = mid
        else:
            lo = mid+1
    return lo


def accepts(c, x, y, direction, amount, out, fee, d):
    if not valid(c, x, y) or not (0 < amount <= MAX and 0 < out <= MAX and 0 <= fee < 10000):
        return False
    net = amount*(10000-fee)//10000
    nx, ny = (x+amount, y-out) if direction else (x-out, y+amount)
    ex, ey = (x+net, y-out) if direction else (x-out, y+net)
    if net <= 0 or not valid(c, nx, ny) or ex <= 0 or ey <= 0:
        return False
    if c[0] == 'stable':
        _, a, sa, sb = c
        ax, by = x*sa*Q, y*sb*Q
        return 0 < d <= ax+by and residual(a,ax,by,d-1)>0 >= residual(a,ax,by,d) and residual(a,ex*sa*Q,ey*sb*Q,d)>=0
    _,va,vb,_,_ = c
    return d == 0 and (ex+va)*(ey+vb)>=(x+va)*(y+vb)


def quote(c,x,y,direction,amount,fee):
    d = witness(c,x,y)
    lo,hi = 0,(y if direction else x)-1
    while lo < hi:
        mid = (lo+hi+1)//2
        if accepts(c,x,y,direction,amount,mid,fee,d):
            lo=mid
        else:
            hi=mid-1
    return (lo,d) if accepts(c,x,y,direction,amount,lo,fee,d) else None


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('curve',choices=['stable','range'])
    p.add_argument('--x',type=int,required=True); p.add_argument('--y',type=int,required=True)
    p.add_argument('--amount',type=int,required=True); p.add_argument('--fee',type=int,required=True)
    p.add_argument('--direction',choices=['a-to-b','b-to-a'],default='a-to-b')
    p.add_argument('--amp',type=int,default=100); p.add_argument('--scale-a',type=int,default=1); p.add_argument('--scale-b',type=int,default=1)
    p.add_argument('--virtual-a',type=int,default=10_000_000); p.add_argument('--virtual-b',type=int,default=10_000_000)
    p.add_argument('--lower',type=int,default=500_000); p.add_argument('--upper',type=int,default=2_000_000)
    a=p.parse_args()
    if not 0 <= a.fee <= 1000: p.error('Fee outside prototype limit (0..1000 bps)')
    c=('stable',a.amp,a.scale_a,a.scale_b) if a.curve=='stable' else ('range',a.virtual_a,a.virtual_b,a.lower,a.upper)
    try: result=quote(c,a.x,a.y,a.direction=='a-to-b',a.amount,a.fee)
    except ValueError as e: p.error(str(e))
    if result is None: p.error('No positive admissible output')
    out,d=result
    print(json.dumps({'curve':a.curve,'direction':a.direction,'grossInput':a.amount,'quotedOutput':out,'feeBps':a.fee,'feeUnits':a.amount-a.amount*(10000-a.fee)//10000,'invariantWitness':d,'warning':'Research quote only; re-read live UTxO and confirm min output before signing.'},indent=2))

if __name__=='__main__': main()
