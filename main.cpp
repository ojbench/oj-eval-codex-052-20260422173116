#include <bits/stdc++.h>
using namespace std;

struct Term { long long a; int b,c,d; };

struct Poly {
    vector<Term> t;
    static bool keycmp(const Term &x, const Term &y){
        if(x.b!=y.b) return x.b>y.b;
        if(x.c!=y.c) return x.c>y.c;
        if(x.d!=y.d) return x.d>y.d;
        return x.a>y.a;
    }
    void simplify(){
        sort(t.begin(), t.end(), [](const Term &x, const Term &y){
            if(x.b!=y.b) return x.b>y.b;
            if(x.c!=y.c) return x.c>y.c;
            if(x.d!=y.d) return x.d>y.d;
            return false;
        });
        vector<Term> r; r.reserve(t.size());
        for(size_t i=0;i<t.size();){
            size_t j=i; long long a=t[i].a; int b=t[i].b,c=t[i].c,d=t[i].d;
            while(j<t.size() && t[j].b==b && t[j].c==c && t[j].d==d){ a+=t[j].a; ++j; }
            if(a!=0) r.push_back({a,b,c,d});
            i=j;
        }
        t.swap(r);
    }
    static Poly add(const Poly &x, const Poly &y){ Poly z; z.t=x.t; z.t.insert(z.t.end(), y.t.begin(), y.t.end()); z.simplify(); return z; }
    static Poly sub(const Poly &x, const Poly &y){ Poly z; z.t=x.t; for(auto u: y.t) z.t.push_back({-u.a,u.b,u.c,u.d}); z.simplify(); return z; }
    static Poly mul(const Poly &x, const Poly &y){ Poly z; z.t.reserve((size_t)x.t.size()*y.t.size());
        for(const auto &u: x.t) for(const auto &v: y.t) z.t.push_back({u.a*v.a, u.b+v.b, u.c+v.c, u.d+v.d});
        z.simplify(); return z; }
    Poly derivate() const{
        Poly r;
        for(const auto &u: t){
            if(u.b){ r.t.push_back({u.a*(long long)u.b, u.b-1, u.c, u.d}); }
            if(u.c){ r.t.push_back({u.a*(long long)u.c, u.b, u.c-1, u.d+1}); }
            if(u.d){ r.t.push_back({-u.a*(long long)u.d, u.b, u.c+1, u.d-1}); }
        }
        r.simplify(); return r;
    }
};

struct Frac{
    Poly p,q; // p/q
    Frac(){}
    explicit Frac(long long v){ p.t.push_back({v,0,0,0}); q.t.push_back({1,0,0,0}); }
    explicit Frac(const Poly &pp){ p=pp; q.t.push_back({1,0,0,0}); }
    Frac(const Poly &pp, const Poly &qq){ p=pp; q=qq; }
    static Frac add(const Frac &x, const Frac &y){ return Frac( Poly::add( Poly::mul(x.p,y.q), Poly::mul(y.p,x.q) ), Poly::mul(x.q,y.q) ); }
    static Frac sub(const Frac &x, const Frac &y){ return Frac( Poly::sub( Poly::mul(x.p,y.q), Poly::mul(y.p,x.q) ), Poly::mul(x.q,y.q) ); }
    static Frac mul(const Frac &x, const Frac &y){ return Frac( Poly::mul(x.p,y.p), Poly::mul(x.q,y.q) ); }
    static Frac divi(const Frac &x, const Frac &y){ return Frac( Poly::mul(x.p,y.q), Poly::mul(x.q,y.p) ); }
    Frac derivate() const{
        Poly p1=p.derivate(); Poly q1=q.derivate();
        Poly num = Poly::sub( Poly::mul(p1,q), Poly::mul(q1,p) );
        Poly den = Poly::mul(q,q);
        return Frac(num, den);
    }
};

struct Parser{
    const string s; int n; int i;
    Parser(const string &str): s(str), n((int)str.size()), i(0){}
    void skip(){ while(i<n && s[i]==' ') ++i; }
    bool match(char c){ skip(); if(i<n && s[i]==c){ ++i; return true;} return false; }
    unsigned long long parseUnsigned(){ unsigned long long v=0; while(i<n && isdigit((unsigned char)s[i])){ v=v*10+(s[i]-'0'); ++i; } return v; }
    long long parseInt(){ skip(); long long sign=1; if(i<n && (s[i]=='+'||s[i]=='-')){ if(s[i]=='-') sign=-1; ++i; }
        long long v=0; bool has=false; while(i<n && isdigit((unsigned char)s[i])){ has=true; v=v*10+(s[i]-'0'); ++i; }
        return sign*(has?v:0);
    }
    bool starts(const string &k){ return s.compare(i, k.size(), k)==0; }
    Term parseSingleFactor(){
        if(starts("x")){
            i+=1; int e=1; if(match('^')) e=(int)parseUnsigned(); return Term{1, e,0,0};
        }else if(starts("sinx")){
            i+=4; int e=1; if(match('^')) e=(int)parseUnsigned(); return Term{1, 0,e,0};
        }else if(starts("cosx")){
            i+=4; int e=1; if(match('^')) e=(int)parseUnsigned(); return Term{1, 0,0,e};
        }else{
            long long val = parseInt(); return Term{val,0,0,0};
        }
    }
    Frac parseAtom(){ skip();
        if(match('(')){
            Frac e = parseExpr(); match(')'); return e;
        }
        long long coef=0; bool hasCoef=false;
        long long sign=1; if(i<n && (s[i]=='+'||s[i]=='-')){ if(s[i]=='-') sign=-1; ++i; }
        int save=i; long long v=0; bool has=false; while(i<n && isdigit((unsigned char)s[i])){ has=true; v=v*10+(s[i]-'0'); ++i; }
        if(has){ coef=v; hasCoef=true; } else i=save;
        Poly cur; cur.t.push_back({1,0,0,0});
        if(hasCoef) cur = Poly::mul(cur, Poly{vector<Term>{{sign*coef,0,0,0}}});
        else if(sign==-1) cur = Poly::mul(cur, Poly{vector<Term>{{-1,0,0,0}}});
        while(true){ skip(); if(i>=n) break; if(s[i]=='+'||s[i]=='-'||s[i]==')'||s[i]=='/') break; if(s[i]=='*'){ ++i; continue; }
            if(starts("x")||starts("sinx")||starts("cosx")){
                Term f=parseSingleFactor(); Poly fac; fac.t.push_back(f); cur=Poly::mul(cur, fac);
            } else if(isdigit((unsigned char)s[i])){
                long long vv=(long long)parseUnsigned(); Poly fac; fac.t.push_back({vv,0,0,0}); cur=Poly::mul(cur, fac);
            } else break;
        }
        cur.simplify(); return Frac(cur);
    }
    Frac parseMulDiv(){ Frac x=parseAtom(); while(true){ skip(); if(i>=n) break; if(s[i]=='*'){ ++i; Frac y=parseAtom(); x=Frac::mul(x,y);} else if(s[i]=='/'){ ++i; Frac y=parseAtom(); x=Frac::divi(x,y);} else break; } return x; }
    Frac parseAddSub(){ Frac x=parseMulDiv(); while(true){ skip(); if(i>=n) break; if(s[i]=='+'){ ++i; Frac y=parseMulDiv(); x=Frac::add(x,y);} else if(s[i]=='-'){ ++i; Frac y=parseMulDiv(); x=Frac::sub(x,y);} else break; } return x; }
    Frac parseExpr(){ return parseAddSub(); }
};

static void printPoly(const Poly &p, ostream &out){
    Poly cp=p; vector<Term> v=cp.t; sort(v.begin(), v.end(), Poly::keycmp);
    if(v.empty()){ out<<"0"; return; }
    bool first=true;
    for(const auto &u: v){
        long long a=u.a; int b=u.b,c=u.c,d=u.d;
        if(first){ if(a<0) out<<"-"; }
        else out<<(a<0?"-":"+");
        long long aa= llabs(a);
        bool isConst=(b==0&&c==0&&d==0);
        if(!(aa==1 && !isConst)) out<<aa;
        if(b){ out<<"x"; if(b!=1) out<<"^"<<b; }
        if(c){ out<<"sinx"; if(c!=1) out<<"^"<<c; }
        if(d){ out<<"cosx"; if(d!=1) out<<"^"<<d; }
        first=false;
    }
}

static void printFrac(const Frac &f, ostream &out){
    Poly p=f.p; Poly q=f.q; p.simplify(); q.simplify();
    if(p.t.empty()){ out<<"0"; return; }
    if(q.t.size()==1 && q.t[0].a==1 && q.t[0].b==0 && q.t[0].c==0 && q.t[0].d==0){ printPoly(p,out); return; }
    out<<"("; printPoly(p,out); out<<")/"; printPoly(q,out);
}

int main(){
    ios::sync_with_stdio(false); cin.tie(nullptr);
    string str; if(!(cin>>str)) return 0;
    Parser ps(str);
    Frac f=ps.parseExpr();
    Frac h=f.derivate();
    printFrac(f, cout); cout<<"\n"; printFrac(h, cout); cout<<"\n";
    return 0;
}
