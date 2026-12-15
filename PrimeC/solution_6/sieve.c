#define _GNU_SOURCE
#include <pthread.h>
#include <sched.h>
#include <math.h>
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <inttypes.h>

#define DEFAULT_LIMIT 1000000u
#define UNROLL 8
#define THRESH 144u

/* One byte per block of 30 integers, one bit per coprime residue. */
typedef struct { unsigned limit, blocks; unsigned char *bitmap; } sieve_t;
static int sieve_create(sieve_t *s, unsigned limit) {
    s->limit=limit; s->blocks=limit/30+1;
    s->bitmap=aligned_alloc(64,(s->blocks+63)&~(size_t)63);
    return s->bitmap != NULL;
}
static const unsigned residues[8]={1,7,11,13,17,19,23,29};
static const unsigned char bit[30]={ [1]=1,[7]=2,[11]=4,[13]=8,[17]=16,[19]=32,[23]=64,[29]=128 };
#define PAT_REPEAT 32u
static void sieve(sieve_t *s) {
    unsigned char *a=s->bitmap; const unsigned BLOCKS=s->blocks, LIMIT=s->limit;
    enum { PERIOD=7*11*13 };
    unsigned char pattern[PERIOD]={0};
    for(unsigned p=7;p<=13;p+=2) {
        if(p==9 || p==15)continue;
        for(unsigned r=0;r<8;r++) { unsigned n=p*residues[r]; unsigned char mask=bit[n%30]; for(unsigned i=n/30;i<PERIOD;i+=p)pattern[i]|=mask; }
    }
    for(unsigned i=0;i<BLOCKS;i+=PERIOD)memcpy(a+i,pattern,BLOCKS-i<PERIOD?BLOCKS-i:PERIOD);
    a[0]=(a[0]&~14u)|1;
    for(unsigned p=17;p<=LIMIT/p;p+=2) {
        unsigned char b=bit[p%30]; if(!b || (a[p/30]&b)) continue;
        if(p<THRESH) {
            unsigned char pat[THRESH*PAT_REPEAT]; memset(pat,0,p);
            for(unsigned r=0;r<8;r++){unsigned n=p*residues[r];pat[n/30]|=bit[n%30];}
            /* mark all multiples, then restore p; no other prime can be marked */
            for(unsigned i=p;i<p*PAT_REPEAT;i*=2)memcpy(pat+i,pat,i);
            unsigned len=p*PAT_REPEAT, i=0;
            /* len is always a multiple of 32. Unaligned vector accesses
             * preserve runtime sizing without relying on loop vectorization. */
            typedef unsigned char vec __attribute__((vector_size(32), aligned(1), may_alias));
            for(;i+len<=BLOCKS;i+=len) {
                unsigned char *dst=a+i;
                for(unsigned j=0;j<len;j+=32)
                    *(vec *)(dst+j) |= *(const vec *)(pat+j);
            }
            for(unsigned j=0;i<BLOCKS;i++,j++)a[i]|=pat[j];
            a[p/30]&=~b;
            continue;
        }
        for(unsigned r=0;r<8;r++) {
            unsigned q=p-p%30+residues[r]; if(q<p)q+=30;
            uint64_t n=(uint64_t)p*q; unsigned i=n/30; unsigned char mask=bit[n%30];
            size_t stride=p, pos=i;
            for(;pos+(UNROLL-1)*stride<BLOCKS;pos+=UNROLL*stride) {
                for(unsigned j=0;j<UNROLL;j++) a[pos+j*stride]|=mask;
            }
            for(;pos<BLOCKS;pos+=stride) a[pos]|=mask;
        }
    }
}
static unsigned count(const sieve_t *s) {
    const unsigned char *a=s->bitmap; unsigned LIMIT=s->limit; unsigned n=(LIMIT>=2)+(LIMIT>=3)+(LIMIT>=5);
    for(unsigned i=0;i<LIMIT/30;i++)n+=8-__builtin_popcount(a[i]);
    for(unsigned r=0;r<8;r++)if((LIMIT/30)*30+residues[r]<=LIMIT && !(a[LIMIT/30]&(1u<<r)))n++;
    return n;
}
static double now(void) {
    struct timespec t; clock_gettime(CLOCK_MONOTONIC,&t);
    return t.tv_sec+t.tv_nsec*1e-9;
}
typedef struct {
    _Alignas(64) uint64_t passes;
    int cpu, error;
    unsigned primes, limit;
} worker_t;
static pthread_barrier_t ready, go;
static double deadline;
static void *worker(void *arg) {
    worker_t *w=arg;
    if(w->cpu>=0) {
        cpu_set_t set; CPU_ZERO(&set); CPU_SET(w->cpu,&set);
        w->error=pthread_setaffinity_np(pthread_self(),sizeof(set),&set);
    }
    pthread_barrier_wait(&ready);
    pthread_barrier_wait(&go);
    sieve_t s={0}; uint64_t passes=0;
    if(!w->error) do {
        free(s.bitmap); s=(sieve_t){0};
        if(!sieve_create(&s,w->limit)){w->error=ENOMEM;break;}
        sieve(&s);
        __asm__ volatile("" : : "r"(s.bitmap) : "memory");
        ++passes;
    } while(now()<deadline);
    w->passes=passes;
    if(s.bitmap){w->primes=count(&s);free(s.bitmap);}
    return NULL;
}
int main(int argc,char **argv) {
    unsigned limit=DEFAULT_LIMIT;
    if(argc>2 && !strcmp(argv[1],"--size")) {
        char *end; unsigned long v=strtoul(argv[2],&end,10);
        if(*end || v<2 || v>1000000000ul) return 2;
        limit=(unsigned)v; argv+=2; argc-=2;
    }
    double secs=argc>1?strtod(argv[1],NULL):5.0;
    long threads=argc>2?strtol(argv[2],NULL,10):1;
    if(!isfinite(secs)||secs<=0||threads<1||threads>CPU_SETSIZE|| (argc!=1&&argc!=2&&argc!=3&&argc!=3+threads)) return 2;
    worker_t *w=aligned_alloc(64,(size_t)threads*sizeof(*w));
    pthread_t *ids=calloc(threads,sizeof(*ids));
    if(!w||!ids)return 1;
    memset(w,0,threads*sizeof(*w));
    for(long i=0;i<threads;i++) {
        w[i].cpu=-1; w[i].limit=limit;
        if(argc>3){char *end;long cpu=strtol(argv[3+i],&end,10);if(*end||cpu<0||cpu>=CPU_SETSIZE)return 2;w[i].cpu=cpu;}
    }
    if(pthread_barrier_init(&ready,NULL,threads+1)||pthread_barrier_init(&go,NULL,threads+1))return 1;
    for(long i=0;i<threads;i++)if(pthread_create(&ids[i],NULL,worker,&w[i])){fprintf(stderr,"Thread creation failed\n");return 1;}
    pthread_barrier_wait(&ready);
    double start=now();deadline=start+secs;
    pthread_barrier_wait(&go);
    uint64_t passes=0;int failed=0; unsigned expected=0;
    for(long i=0;i<threads;i++) {
        pthread_join(ids[i],NULL);passes+=w[i].passes; if(i==0)expected=w[i].primes;
        if(w[i].error||w[i].primes!=expected || (limit==DEFAULT_LIMIT && w[i].primes!=78498)){fprintf(stderr,"Worker %ld failed: error=%d primes=%u\n",i,w[i].error,w[i].primes);failed=1;}
    }
    double elapsed=now()-start;
    pthread_barrier_destroy(&ready);pthread_barrier_destroy(&go);free(w);free(ids);
    if(failed)return 1;
    fprintf(stderr,"Count: %u primes on every worker\n",expected);
    printf("bilbs84-PrimeChatGPTC;%" PRIu64 ";%.6f;%ld;algorithm=wheel,faithful=yes,bits=1\n",passes,elapsed,threads);
    return 0;
}
