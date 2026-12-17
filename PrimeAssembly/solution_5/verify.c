#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
typedef struct { uint64_t limit, blocks; uint8_t *bitmap; } sieve_t;
extern sieve_t *sieve_create(uint64_t);
extern void sieve_run(sieve_t *), sieve_destroy(sieve_t *);
extern uint64_t sieve_count(const sieve_t *);
int main(void) {
    const unsigned sizes[]={0,1,2,3,5,7,29,30,31,49,50,97,100,999,1000,10000,999999,1000000,10000000};
    const unsigned residues[]={1,7,11,13,17,19,23,29};
    for(size_t k=0;k<sizeof sizes/sizeof *sizes;k++) {
        unsigned n=sizes[k];
        unsigned char *ref=calloc((size_t)n+1,1);
        sieve_t *s=sieve_create(n);
        if(!ref||!s) return 2;
        ref[0]=1; if(n>=1) ref[1]=1;
        for(unsigned p=2;p<=n/p;p++) if(!ref[p])
            for(unsigned j=p*p;j<=n;j+=p) ref[j]=1;
        sieve_run(s);
        uint64_t count=0;
        for(unsigned j=0;j<=n;j++) count+=!ref[j];
        for(uint64_t b=0;b<s->blocks;b++) for(unsigned i=0;i<8;i++) {
            uint64_t j=30*b+residues[i];
            if(j<=n && ((s->bitmap[b]>>i)&1)!=ref[j]) {
                fprintf(stderr,"Bitmap mismatch: limit=%u n=%lu\n",n,(unsigned long)j); return 1;
            }
        }
        if(sieve_count(s)!=count) { fprintf(stderr,"Count mismatch: %u\n",n); return 1; }
        printf("limit=%u count=%lu OK\n",n,(unsigned long)count);
        sieve_destroy(s); free(ref);
    }
    return 0;
}
