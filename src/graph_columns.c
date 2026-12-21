#include <R.h>
#include <Rinternals.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

/* Bounded canonical v1 byte ranges. No row objects, string interning, or
 * intermediate JSON document. The ordinal one is written as 1e0 in v1. */
SEXP scwb_graph_column_bytes(SEXP what, SEXP start, SEXP nodes, SEXP src, SEXP dst, SEXP values) {
    int k = asInteger(what), begin = asInteger(start);
    if (k < 0 || k > 3 || begin < 0 || TYPEOF(nodes)!=STRSXP ||
        TYPEOF(src)!=INTSXP || TYPEOF(dst)!=INTSXP || TYPEOF(values)!=REALSXP ||
        XLENGTH(src)!=XLENGTH(dst) || XLENGTH(src)!=XLENGTH(values) ||
        XLENGTH(src)>999999999 || XLENGTH(nodes)>999999999)
        error("Invalid graph column range");
    int n = k==3 ? LENGTH(nodes) : LENGTH(src);
    if (begin >= n) error("Graph column offset out of range");
    int end = begin + 1024 < n ? begin + 1024 : n;
    size_t cap = (end-begin)*1400u;
    char *buf = R_alloc(cap, 1), *p = buf;
    const char *hex="0123456789abcdef";
    for (int i=begin;i<end;i++) {
        if(i) *p++=',';
        if(k==0){
            uint64_t bits;
            double v=REAL(values)[i];
            memcpy(&bits,&v,8);
            *p++='"';
            for(int j=0;j<8;j++,bits>>=8){
                *p++=hex[(bits>>4)&15]; *p++=hex[bits&15];
            }
            *p++='"';
        } else if(k==1){
            p+=sprintf(p,"{\"direction\":\"undirected\",\"edge_id\":\"edge.%09d\",\"kind\":\"ordinary\"}",i+1);
        } else for(int j=0;j<(k==2?2:1);j++){
            int at = k==3 ? i+1 : INTEGER(j?dst:src)[i];
            if(at<1 || at>LENGTH(nodes)) error("Invalid graph endpoint");
            const char *s = translateCharUTF8(STRING_ELT(nodes,at-1));
            if(strlen(s)>256) error("Invalid graph node");
            if(k==2) p+=sprintf(p,"%s{\"edge_id\":\"edge.%09d\",\"incidence_id\":\"incidence.%09d\",",j?",":"",i+1,2*i+j+1);
            else *p++='{';
            p+=sprintf(p,"\"node_id\":\"");
            while(*s){
                if((unsigned char)*s<32) error("Invalid graph node");
                if(*s=='"' || *s=='\\') *p++='\\';
                *p++=*s++;
            }
            *p++='"';
            if(k==2) p+=sprintf(p,",\"ordinal\":%s,\"role\":\"member\"",j?"1e0":"0");
            *p++='}';
        }
    }
    SEXP result = PROTECT(allocVector(RAWSXP,p-buf));
    memcpy(RAW(result),buf,p-buf);
    UNPROTECT(1);
    return result;
}
