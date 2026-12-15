#include <R.h>
#include <Rinternals.h>
#include <R_ext/Utils.h>
#include <stdint.h>
#include <string.h>
#include <math.h>

/* Bounded fast subset of the EXISTING canonical graph row contract.
 * All rows are eligible before allocation. Escapes, non-ASCII, noncanonical
 * numbers, classes and unfamiliar shapes use the unchanged R implementation. */
typedef struct {
    const char *s[5]; int len[5]; double ordinal;
    char number[32]; int number_len;
} graph_row;
static const char *node_keys[] = {"node_id"};
static const char *edge_keys[] = {"direction", "edge_id", "kind"};
static const char *attr_value_keys[] = {"entity_ordinal", "field_ordinal", "scope", "value"};
static const char *inc_keys[] = {"edge_id", "incidence_id", "node_id", "ordinal", "role"};
static int component(SEXP x) {
    if (TYPEOF(x)!=STRSXP || Rf_isObject(x) || ALTREP(x) || ATTRIB(x)!=R_NilValue || XLENGTH(x)!=1 || STRING_ELT(x,0)==NA_STRING) return 0;
    const char *s=CHAR(STRING_ELT(x,0));
    return !strcmp(s,"nodes") ? 1 : !strcmp(s,"edges") ? 3 : !strcmp(s,"incidences") ? 5 : !strcmp(s,"attribute_values") ? 4 : 0;
}
static const char **keys(int nf) {return nf==1 ? node_keys : nf==3 ? edge_keys : nf==4 ? attr_value_keys : inc_keys;}
static int plain(SEXP x, SEXPTYPE type) {
    return TYPEOF(x)==type && !Rf_isObject(x) && !ALTREP(x) && ATTRIB(x)==R_NilValue;
}
static int ascii(SEXP x, const char **out, int *len) {
    if (!plain(x,STRSXP) || XLENGTH(x)!=1) return 0;
    SEXP v=STRING_ELT(x,0);
    if(v==NA_STRING || Rf_getCharCE(v)==CE_BYTES || Rf_getCharCE(v)==CE_LATIN1) return 0;
    int n=LENGTH(v);if(n<1 || n>256)return 0;
    const unsigned char *p=(const unsigned char *)CHAR(v);
    for(int i=0;i<n;i++)if(p[i]<32 || p[i]>126 || p[i]=='"' || p[i]=='\\')return 0;
    *out=(const char *)p;*len=n;return 1;
}
static int ordinal_text(double x, char *out) {
    if(!R_FINITE(x) || x<0 || x>999999999999999.0 || floor(x)!=x)return 0;
    if(x==0){out[0]='0';out[1]=0;return 1;}
    uint64_t n=(uint64_t)x;char reverse[16],digits[16];int nd=0;
    while(n){reverse[nd++]=(char)('0'+n%10);n/=10;}
    for(int j=0;j<nd;j++)digits[j]=reverse[nd-1-j];
    int last=nd-1;while(last>0 && digits[last]=='0')last--;
    int at=0;out[at++]=digits[0];
    if(last){out[at++]='.';for(int j=1;j<=last;j++)out[at++]=digits[j];}
    out[at++]='e';int exp=nd-1;if(exp>=10)out[at++]='1';out[at++]=(char)('0'+exp%10);out[at]=0;return at;
}
static int number(SEXP x,graph_row *r) {
    if(Rf_isObject(x)||ALTREP(x)||XLENGTH(x)!=1 || (TYPEOF(x)!=INTSXP && TYPEOF(x)!=REALSXP))return 0;
    double value=TYPEOF(x)==INTSXP ? (INTEGER_ELT(x,0)==NA_INTEGER ? NA_REAL : INTEGER_ELT(x,0)) : REAL_ELT(x,0);
    int n=ordinal_text(value,r->number);if(!n)return 0;
    if(ATTRIB(x)!=R_NilValue) {
        int seen=0;
        for(SEXP a=ATTRIB(x);a!=R_NilValue;a=CDR(a)) {
            if(TYPEOF(TAG(a))!=SYMSXP)return 0;
            const char *name=CHAR(PRINTNAME(TAG(a)));int flag=0;
            if(!strcmp(name,"operation_pack_json_number"))flag=1;
            else if(!strcmp(name,"operation_pack_canonical_number"))flag=2;
            else return 0;
            SEXP v=CAR(a);
            if((seen&flag)||!plain(v,STRSXP)||XLENGTH(v)!=1||STRING_ELT(v,0)==NA_STRING ||
                LENGTH(STRING_ELT(v,0))!=n || memcmp(CHAR(STRING_ELT(v,0)),r->number,(size_t)n))return 0;
            seen|=flag;
        }
        if(seen!=3)return 0;
    }
    r->ordinal=value;r->number_len=n;return 1;
}
static int span_is(const char *text, int len, const char *literal) {
    return (size_t)len == strlen(literal) && !memcmp(text, literal, (size_t)len);
}

static int nonnegative_ordinal(const char *text, int len) {
    if (len < 1 || len > 19 || (len > 1 && text[0] == '0')) return 0;
    for (int i = 0; i < len; i++)
        if (text[i] < '0' || text[i] > '9') return 0;
    return len < 19 || memcmp(text, "9223372036854775807", 19) <= 0;
}

/* Prove only the finite hexadecimal subset. The declaration still determines
 * the value's type. This proof never decodes or changes any float64 bits. */
static int finite_hex_attribute(const graph_row *row) {
    if (!nonnegative_ordinal(row->s[0], row->len[0]) ||
        !nonnegative_ordinal(row->s[1], row->len[1])) return 0;
    const char *scope = row->s[2];
    int scope_len = row->len[2];
    if (!span_is(scope, scope_len, "graph") && !span_is(scope, scope_len, "node") &&
        !span_is(scope, scope_len, "edge") && !span_is(scope, scope_len, "incidence")) return 0;
    if (row->len[3] != 16) return 0;
    const char *hex = row->s[3];
    for (int i = 0; i < 16; i++)
        if (!(hex[i] >= '0' && hex[i] <= '9') && !(hex[i] >= 'a' && hex[i] <= 'f')) return 0;
    /* The 11 exponent bits span the last two bytes in little-endian order. */
    return !(hex[12] == 'f' && (hex[14] == '7' || hex[14] == 'f') && hex[15] == 'f');
}

static int enums(int nf,const graph_row *r) {
    if(nf==4)return finite_hex_attribute(r);
    if(nf==3)return (!strcmp(r->s[0],"directed")||!strcmp(r->s[0],"undirected")) &&
        (!strcmp(r->s[2],"ordinary")||!strcmp(r->s[2],"hyper"));
    if(nf==5)return !strcmp(r->s[4],"tail")||!strcmp(r->s[4],"head")||!strcmp(r->s[4],"member");
    return 1;
}
static int row_value(SEXP x,int nf,graph_row *r) {
    if(TYPEOF(x)!=VECSXP||Rf_isObject(x)||ALTREP(x)||XLENGTH(x)!=nf)return 0;
    SEXP names=Rf_getAttrib(x,R_NamesSymbol);
    if(!plain(names,STRSXP)||XLENGTH(names)!=nf)return 0;
    for(SEXP a=ATTRIB(x);a!=R_NilValue;a=CDR(a))if(TAG(a)!=R_NamesSymbol)return 0;
    const char **k=keys(nf);int seen=0;
    for(int j=0;j<nf;j++) {
        if(STRING_ELT(names,j)==NA_STRING)return 0;
        const char *name=CHAR(STRING_ELT(names,j));int found=-1;
        for(int i=0;i<nf;i++)if(!strcmp(k[i],name)){found=i;break;}
        if(found<0 || (seen&(1<<found)))return 0;seen|=1<<found;
        if(nf==5 && found==3){if(!number(VECTOR_ELT(x,j),r))return 0;}
        else if(!ascii(VECTOR_ELT(x,j),&r->s[found],&r->len[found]))return 0;
    }
    return enums(nf,r);
}
static int render(const graph_row *r,int nf,char *out) {
    const char **k=keys(nf);int at=0;out[at++]='{';
    for(int j=0;j<nf;j++) {
        if(j)out[at++]=',';out[at++]='"';int n=(int)strlen(k[j]);memcpy(out+at,k[j],(size_t)n);at+=n;
        out[at++]='"';out[at++]=':';
        if(nf==5 && j==3){memcpy(out+at,r->number,(size_t)r->number_len);at+=r->number_len;}
        else {out[at++]='"';memcpy(out+at,r->s[j],(size_t)r->len[j]);at+=r->len[j];out[at++]='"';}
    }
    out[at++]='}';out[at]=0;return at;
}
static int allowance(SEXP bound,R_xlen_t n,double total,int carrier) {
    if(!plain(bound,REALSXP)||XLENGTH(bound)!=1)return 0;
    double b=REAL_ELT(bound,0);
    return R_FINITE(b)&&b>0&&n<=16384&&total<=b&&total+(double)carrier*n+16384<=8*b;
}
SEXP scwb_graph_rows_encode(SEXP comp,SEXP rows,SEXP bound,SEXP materialize) {
    int nf=component(comp);if(!nf||!plain(rows,VECSXP)||TYPEOF(materialize)!=LGLSXP||XLENGTH(materialize)!=1||LOGICAL_ELT(materialize,0)==NA_LOGICAL)return R_NilValue;
    R_xlen_t n=XLENGTH(rows);if(n>16384)return R_NilValue;
    double total=0;graph_row r;char buffer[1024];
    for(R_xlen_t i=0;i<n;i++) {
        if(!(i%128))R_CheckUserInterrupt();
        if(!row_value(VECTOR_ELT(rows,i),nf,&r))return R_NilValue;
        total+=render(&r,nf,buffer);
    }
    if(!allowance(bound,n,total,256))return R_NilValue;
    if(!LOGICAL_ELT(materialize,0))return Rf_ScalarLogical(1);
    SEXP out=PROTECT(Rf_allocVector(STRSXP,n));
    for(R_xlen_t i=0;i<n;i++) {
        if(!(i%128))R_CheckUserInterrupt();
        if(!row_value(VECTOR_ELT(rows,i),nf,&r))Rf_error("Graph row eligibility changed.");
        int len=render(&r,nf,buffer);SET_STRING_ELT(out,i,Rf_mkCharLenCE(buffer,len,CE_UTF8));
    }
    UNPROTECT(1);return out;
}
/* Parse ONLY the exact canonical bytes emitted above. General JSON, including
 * valid alternative spellings, always remains with the original parser. */
static int take(const char **p,const char *end,const char *literal) {
    size_t n=strlen(literal);if((size_t)(end-*p)<n||memcmp(*p,literal,n))return 0;*p+=n;return 1;
}
static int text_number(const char *p,int n,graph_row *r) {
    if(n==1 && p[0]=='0'){r->ordinal=0;r->number[0]='0';r->number[1]=0;r->number_len=1;return 1;}
    if(n<3||n>24||p[0]<'1'||p[0]>'9')return 0;
    uint64_t sig=0;int digits=0,fraction=0,dot=0,at=0;
    for(;at<n && p[at]!='e';at++) {
        if(p[at]=='.'){if(dot||!digits)return 0;dot=1;continue;}
        if(p[at]<'0'||p[at]>'9'||digits>=15)return 0;
        sig=sig*10+(unsigned)(p[at]-'0');digits++;if(dot)fraction++;
    }
    if(at>=n-1||p[at]!='e'||(dot&&!fraction))return 0;
    at++;int exp=0;if(n-at>2||(n-at>1&&p[at]=='0'))return 0;
    for(;at<n;at++){if(p[at]<'0'||p[at]>'9')return 0;exp=exp*10+p[at]-'0';}
    if(exp>14||exp<fraction)return 0;
    for(int i=fraction;i<exp;i++){if(sig>999999999999999ULL/10)return 0;sig*=10;}
    int len=ordinal_text((double)sig,r->number);
    if(len!=n||memcmp(r->number,p,(size_t)n))return 0;
    r->number_len=len;r->ordinal=(double)sig;return 1;
}
static int row_at(const char **cursor,const char *end,int nf,graph_row *r) {
    const char *p=*cursor;const char **k=keys(nf);
    if(!take(&p,end,"{"))return 0;
    for(int j=0;j<nf;j++) {
        if(j&&!take(&p,end,","))return 0;
        if(!take(&p,end,"\"")||!take(&p,end,k[j])||!take(&p,end,"\":"))return 0;
        if(nf==5&&j==3) {
            const char *start=p;while(p<end&&*p!=',')p++;
            if(!text_number(start,(int)(p-start),r))return 0;
        } else {
            if(!take(&p,end,"\""))return 0;const char *start=p;
            while(p<end&&*p!='"') {unsigned char b=(unsigned char)*p;if(b<32||b>126||b=='\\')return 0;p++;}
            int n=(int)(p-start);if(n<1||n>256||!take(&p,end,"\""))return 0;
            r->s[j]=start;r->len[j]=n;
        }
    }
    if(!take(&p,end,"}"))return 0;
    /* Raw string spans are not NUL-terminated. Compare via a rendered value's
     * fixed enum lengths instead of strcmp on those spans. */
    if(nf==3) {
        int dir=(r->len[0]==8&&!memcmp(r->s[0],"directed",8))||(r->len[0]==10&&!memcmp(r->s[0],"undirected",10));
        int kind=(r->len[2]==8&&!memcmp(r->s[2],"ordinary",8))||(r->len[2]==5&&!memcmp(r->s[2],"hyper",5));
        if(!dir||!kind)return 0;
    }
    if(nf==5&&!((r->len[4]==4&&!memcmp(r->s[4],"tail",4))||(r->len[4]==4&&!memcmp(r->s[4],"head",4))||(r->len[4]==6&&!memcmp(r->s[4],"member",6))))return 0;
    if(nf==4&&!finite_hex_attribute(r))return 0;
    *cursor=p;return 1;
}
static int row_text(SEXP value,int nf,graph_row *r) {
    if(value==NA_STRING||Rf_getCharCE(value)==CE_BYTES||Rf_getCharCE(value)==CE_LATIN1)return 0;
    const char *p=CHAR(value),*end=p+LENGTH(value);
    return row_at(&p,end,nf,r) && p==end;
}
SEXP scwb_graph_rows_decode(SEXP comp,SEXP texts,SEXP bound,SEXP materialize) {
    int nf=component(comp);if(!nf||!plain(texts,STRSXP)||TYPEOF(materialize)!=LGLSXP||XLENGTH(materialize)!=1||LOGICAL_ELT(materialize,0)==NA_LOGICAL)return R_NilValue;
    R_xlen_t n=XLENGTH(texts);if(n>16384)return R_NilValue;double total=0;graph_row r;
    for(R_xlen_t i=0;i<n;i++) {if(!(i%128))R_CheckUserInterrupt();if(!row_text(STRING_ELT(texts,i),nf,&r))return R_NilValue;total+=LENGTH(STRING_ELT(texts,i));}
    if(!allowance(bound,n,total,1024))return R_NilValue;
    if(!LOGICAL_ELT(materialize,0))return Rf_ScalarLogical(1);
    SEXP out=PROTECT(Rf_allocVector(VECSXP,n)),names=PROTECT(Rf_allocVector(STRSXP,nf));const char **k=keys(nf);
    for(int j=0;j<nf;j++)SET_STRING_ELT(names,j,Rf_mkChar(k[j]));
    for(R_xlen_t i=0;i<n;i++) {
        if(!(i%128))R_CheckUserInterrupt();if(!row_text(STRING_ELT(texts,i),nf,&r))Rf_error("Graph row eligibility changed.");
        SEXP row=PROTECT(Rf_allocVector(VECSXP,nf));Rf_setAttrib(row,R_NamesSymbol,names);
        for(int j=0;j<nf;j++) {
            if(nf==5&&j==3) {
                SEXP v=PROTECT(r.ordinal==0?Rf_ScalarInteger(0):Rf_ScalarReal(r.ordinal));
                SEXP token=PROTECT(Rf_allocVector(STRSXP,1));
                SET_STRING_ELT(token,0,Rf_mkCharLenCE(r.number,r.number_len,CE_UTF8));
                Rf_setAttrib(v,Rf_install("operation_pack_json_number"),token);
                Rf_setAttrib(v,Rf_install("operation_pack_canonical_number"),token);
                SET_VECTOR_ELT(row,j,v);UNPROTECT(2);
            } else {
                SEXP v=PROTECT(Rf_allocVector(STRSXP,1));
                SET_STRING_ELT(v,0,Rf_mkCharLenCE(r.s[j],r.len[j],CE_UTF8));
                SET_VECTOR_ELT(row,j,v);UNPROTECT(1);
            }
        }
        SET_VECTOR_ELT(out,i,row);UNPROTECT(1);
    }
    UNPROTECT(2);return out;
}

/* Closed canonical transport proof BEFORE any general JSON materialization.
 * This prevents a speculative parser from weakening duplicate/depth/byte
 * rejection on malformed input. Every other shape uses the old strict parser. */
static int decimal_string(const char **cursor,const char *end,uint64_t *value) {
    const char *p=*cursor;if(!take(&p,end,"\""))return 0;
    const char *start=p;uint64_t n=0;
    while(p<end&&*p!='"') {
        if(*p<'0'||*p>'9'||p-start>=19||n>(9223372036854775807ULL-(unsigned)(*p-'0'))/10)return 0;
        n=n*10+(unsigned)(*p-'0');p++;
    }
    if(p==start||(p-start>1&&*start=='0')||!take(&p,end,"\""))return 0;
    *value=n;*cursor=p;return 1;
}
SEXP scwb_graph_partition_canonical(SEXP text,SEXP bound) {
    if(!plain(text,STRSXP)||XLENGTH(text)!=1||STRING_ELT(text,0)==NA_STRING)return R_NilValue;
    SEXP x=STRING_ELT(text,0);if(Rf_getCharCE(x)==CE_BYTES||Rf_getCharCE(x)==CE_LATIN1)return R_NilValue;
    const char *p=CHAR(x),*end=p+LENGTH(x);int nf=0;
    if(!take(&p,end,"{\"component\":\""))return R_NilValue;
    if(take(&p,end,"nodes\""))nf=1;
    else if(take(&p,end,"edges\""))nf=3;
    else if(take(&p,end,"incidences\""))nf=5;
    else if(take(&p,end,"attribute_values\""))nf=4;
    else return R_NilValue;
    uint64_t first=0,count=0;
    if(!take(&p,end,",\"first_ordinal\":")||!decimal_string(&p,end,&first)||
       !take(&p,end,",\"partition_identity\":{\"scheme\":\"scworkbench.graph.partition.v1\",\"sha256\":\""))return R_NilValue;
    for(int i=0;i<64;i++){if(p==end||!((*p>='0'&&*p<='9')||(*p>='a'&&*p<='f')))return R_NilValue;p++;}
    if(!take(&p,end,"\"},\"row_count\":")||!decimal_string(&p,end,&count)||count<1||count>16384||
       !take(&p,end,",\"rows\":["))return R_NilValue;
    graph_row r;
    for(uint64_t i=0;i<count;i++) {
        if(!(i%128))R_CheckUserInterrupt();
        if((i&&!take(&p,end,","))||!row_at(&p,end,nf,&r))return R_NilValue;
    }
    if(!take(&p,end,"],\"schema\":\"scworkbench.graph.component_partition.v1\"}")||p!=end||
       !allowance(bound,(R_xlen_t)count,LENGTH(x),1024))return R_NilValue;
    return Rf_ScalarLogical(1);
}
