#define main bench_main
#include "sieve.c"
#undef main
int main(void) {
 for(unsigned k=2;k<=1000000;k=k<300?k+1:k<10000?k+137:k<100000?k+7919:k==1000000?1000001:k+((1000000-k<79191)?1000000-k:79191)) {
  sieve_t s; if(!sieve_create(&s,k))return 1; sieve(&s);
  unsigned char *ref=calloc(k+1,1); if(!ref)return 1;
  for(unsigned p=2;p<=k/p;p++)if(!ref[p])for(unsigned j=p*p;j<=k;j+=p)ref[j]=1;
  unsigned total=0;
  for(unsigned n=2;n<=k;n++){int prime=n==2||n==3||n==5||(bit[n%30]&&!(s.bitmap[n/30]&bit[n%30]));if(prime==ref[n]){fprintf(stderr,"Mismatch %u at %u\n",n,k);return 1;}total+=!ref[n];}
  if(count(&s)!=total)return 1;
  free(ref);free(s.bitmap);
 }
 puts("Full bitmap and count verified across runtime sizes");
}
