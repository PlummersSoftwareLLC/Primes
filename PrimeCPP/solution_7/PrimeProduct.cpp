// Original C++20 W30 residue-product Eratosthenes research entry.
// Private submission preparation: category and final results await review.
#include <array>
#include <chrono>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <iostream>
#include <iomanip>
#include <memory>
#include <vector>
#include <bit>
#include <stdexcept>
#include <string>
#include <algorithm>
#include <cstddef>
#include <string_view>
#include <sstream>
#include <locale>
#include <type_traits>
using U=std::uint64_t;
using B=std::uint8_t;
constexpr U gate=101*101*101,seed_len=(gate-1)/30+1;
constexpr std::array<U,8> res={1,7,11,13,17,19,23,29};
constexpr std::array<U,8> gap={6,4,2,4,2,4,6,2};
constexpr std::array<U,22> small={7,11,13,17,19,23,29,31,37,41,43,47,53,59,61,67,71,73,79,83,89,97};
consteval auto ranks(){std::array<B,30> a{};a.fill(255);for(unsigned i=0;i<8;++i)a[res[i]]=B(i);return a;}
constexpr auto rank=ranks();
constexpr void mark(B* bits,U n){bits[n/30]|=B(1u<<rank[n%30]);}
constexpr void seed(B* bits,U n){
 if(n>=1) bits[0]=1;
 for(U p:small){U q=p,r=rank[p%30],bound=n/p;for(;q<=bound;q+=gap[r],r=(r+1)%8)mark(bits,p*q);}
}
consteval auto make_seed(){std::array<B,seed_len> a{};seed(a.data(),gate-1);return a;}
constexpr auto partial=make_seed();
constexpr bool partial_marked(U n){return (partial[n/30]>>(rank[n%30]))&1;}
static_assert(!partial_marked(97)&&partial_marked(97*97)&&!partial_marked(101*101));
/* The pass is a fresh class object. Its exact-size dynamic wheel bitmap
 * and every materialized cofactor/root/marker scratch array are members.
 * Method loop variables are transient control flow, not retained sieve state.
 */
struct Free{void operator()(B*p)const noexcept{std::free(p);}};
class Sieve final {
public:
 const U n,bitmap_bytes;
private:
 struct Scratch {
  std::uint16_t row[8][341],roots[512];
  std::size_t lo[8],hi[8],nr;
  U base[8];B mask[8];
 };
 std::unique_ptr<B,Free> data_;
 Scratch scratch_{};

 void fallback(){
  B*b=bytes();
  for(U p=101,r=rank[p%30];p<=n/p;p+=gap[r],r=(r+1)%8)if(!(b[p/30]&(1u<<r)))
   for(U q=p,t=r;q<=n/p;q+=gap[t],t=(t+1)%8)mark(b,p*q);
 }
 void extract(){
  Scratch& f=scratch_;
  f.nr=0;for(unsigned r=0;r<8;++r)f.lo[r]=f.hi[r]=0;
  const U bound=n/101;
  for(U row=0;row<=bound/30;++row){
   unsigned c=unsigned(B(~bytes()[row]));
   while(c){unsigned r=std::countr_zero(c);c&=c-1;
    U q=row*30+res[r];if(q<101||q>bound)continue;
    if(f.hi[r]>=341||row>340)throw std::logic_error("row bound");
    f.row[r][f.hi[r]++]=std::uint16_t(row);
    if(q<=n/q){if(f.nr>=512)throw std::logic_error("root bound");f.roots[f.nr++]=std::uint16_t(q);}
   }
  }
 }
 void mark_lane(unsigned r,U p){
  Scratch& f=scratch_;
  B*const target=bytes()+f.base[r];
  const std::uint16_t*rows=f.row[r];
  const std::size_t hi=f.hi[r];
  const B mask=f.mask[r];
  std::size_t j=f.lo[r];
  for(;j+4<=hi;j+=4){target[p*rows[j]]|=mask;target[p*rows[j+1]]|=mask;target[p*rows[j+2]]|=mask;target[p*rows[j+3]]|=mask;}
  for(;j<hi;++j)target[p*rows[j]]|=mask;
 }
 void tail(){
  Scratch& f=scratch_;
  for(std::size_t i=0;i<f.nr;++i){
   U p=f.roots[i],bound=n/p,pbase=p/30,prem=p%30,bbase=bound/30,brem=bound%30;
   std::size_t events=0;
   for(unsigned r=0;r<8;++r){
    U lo=pbase+(res[r]<prem),hi=bbase-(res[r]>brem);
    while(f.lo[r]<f.hi[r]&&f.row[r][f.lo[r]]<lo)++f.lo[r];
    while(f.hi[r]>f.lo[r]&&f.row[r][f.hi[r]-1]>hi)--f.hi[r];
    events+=f.hi[r]-f.lo[r];
   }
   if(!events)continue;
   for(unsigned r=0;r<8;++r){U v=p*res[r];f.base[r]=v/30;f.mask[r]=B(1u<<rank[v%30]);}
   for(unsigned r=0;r<8;++r)if(f.lo[r]!=f.hi[r])mark_lane(r,p);
  }
 }
 void clear_padding(){
  if(!bitmap_bytes)return;
  B live=0xff;const U rem=n%30;
  if(rem){live=0;for(unsigned r=0;r<8;++r)if(res[r]<=rem)live|=B(1u<<r);}
  bytes()[bitmap_bytes-1]&=live;
 }
public:
 /* One byte per nonempty W30 row; n=0 needs zero bytes. If n is a
  * multiple of 30 the final represented row at n-1 is complete.
  * No uint64 alignment padding is included in the requested allocation.
  */
 explicit Sieve(U limit,bool compiled)
  :n(limit),bitmap_bytes(n/30+(n%30!=0)),
   data_(bitmap_bytes?static_cast<B*>(std::calloc(bitmap_bytes,sizeof(B))):nullptr){
  if(bitmap_bytes&&!data_)throw std::bad_alloc{};
  if(compiled&&n<gate){
   if(bitmap_bytes)std::memcpy(bytes(),partial.data(),bitmap_bytes);
  }else seed(bytes(),n);
  if(n>=gate)fallback();
  else if(n>=101*101){extract();tail();}
  // There is no remaining unsieved composite below 101^2.
  clear_padding();
 }
 Sieve(const Sieve&)=delete;Sieve& operator=(const Sieve&)=delete;
 Sieve(Sieve&&)=delete;Sieve& operator=(Sieve&&)=delete;
 B* bytes(){return data_.get();}
 const B* bytes()const{return data_.get();}
 bool prime(U k)const{
  if(k<2||k>n)return false;
  if(k==2||k==3||k==5)return true;
  B r=rank[k%30];return r!=255&&!(bytes()[k/30]&(1u<<r));
 }
};
static Sieve run(U n,bool compiled){return Sieve(n,compiled);}
static std::vector<B> oracle(U n){
 std::vector<B>a(n+1,1);a[0]=0;if(n>=1)a[1]=0;
 for(U p=2;p<=n/p;++p)if(a[p])for(U v=p*p;v<=n;v+=p)a[v]=0;
 return a;
}
static U verify(const Sieve&s,const std::vector<B>&a){
 if(a.size()!=s.n+1||s.bitmap_bytes!=s.n/30+(s.n%30!=0)||(s.bitmap_bytes&&!s.bytes()))throw std::logic_error("bitmap size mismatch");
 if(s.bitmap_bytes&&s.n%30){B live=0;for(unsigned r=0;r<8;++r)if(res[r]<=s.n%30)live|=B(1u<<r);if(s.bytes()[s.bitmap_bytes-1]&B(~live))throw std::logic_error("inactive padding nonzero");}
 U count=0;
 for(U i=0;i<=s.n;++i){
  bool got=s.prime(i);if(got!=bool(a[i]))throw std::logic_error("oracle mismatch n="+std::to_string(s.n)+" i="+std::to_string(i));
  count+=got;
 }
 return count;
}
static void test(){
 std::vector<U> limits={0,1,2,3,4,5,7,8,10,11,12,49,50,97,100,101,120,121,122,209,210,211,220,221,222,999,1000,1001,10200,10201,10202,10000,65535,99999,100000,999999,1000000,1000001,1030299,1030300,1030301,1030302,1040000,1050702,1050703,1050704,1113120,1113121,1500000,2000000};
 std::uint32_t rng=5797491;
 for(unsigned j=0;j<16;++j){rng=rng*1664525u+1013904223u;limits.push_back(rng%1800000u);}
 const U exact_rows[]={6,7,13,14,29,30,31,59,60,61,89,90,91,119,120,121,929,930,931,999989,999990,999991,1030290,1030320};
 for(U n:exact_rows)limits.push_back(n);
 for(U n=0;n<128;++n)limits.push_back(n);
 U comparisons=0;
 for(U n:limits){
  auto a=oracle(n);auto compiled=run(n,true);auto direct=run(n,false);
  verify(compiled,a);verify(direct,a);comparisons+=2*(n+1);
  if(compiled.bitmap_bytes!=direct.bitmap_bytes||(compiled.bitmap_bytes&&std::memcmp(compiled.bytes(),direct.bytes(),compiled.bitmap_bytes)!=0))throw std::logic_error("compiled/direct bitmap parity");
 }
 // Two fresh class instances are independent even when both remain alive.
 auto a=oracle(10201);auto first=run(10201,true);auto second=run(10201,true);
 if(first.bytes()==second.bytes())throw std::logic_error("shared bitmap state");
 first.bytes()[7/30]^=B(1u<<rank[7%30]);bool rejected=false;
 try{verify(first,a);}catch(const std::logic_error&){rejected=true;}
 if(!rejected)throw std::logic_error("mutation not detected");
 verify(second,a);
 std::cout<<"PASS "<<limits.size()<<" bounds x 2 modes, "<<comparisons<<" full independent flag comparisons, exact bitmap/parity, isolation and mutation controls\n";
 std::cout.flush();if(!std::cout)throw std::runtime_error("test diagnostic write failed");
}
extern void observe_faithful_cpp(const B*,std::size_t);
extern U observation_faithful_cpp();
static_assert(!std::is_move_constructible_v<Sieve>);
// Linux affinity is the only platform-specific layer in this validation harness.
#include <thread>
#include <barrier>
#include <optional>
#include <atomic>
#include <sstream>
#include <string_view>
#include <locale>
#include <set>
#include <pthread.h>
#include <sched.h>
#include "dynamic-affinity.hpp"
#include "entry-topology.hpp"
// Test-only fault injection. Normal builds contain no probe state, waits,
// or artificial failures; the only successful-cycle change is a peer-stop check.
#if defined(PRIMELAB_CANCELLATION_TEST)
struct FaultProbe{
 enum class Kind{pass_failure,thread_creation,affinity,final_mutation};
 Kind kind;
 U trigger;
 std::array<std::atomic<U>,2> completed{};
 std::array<std::atomic<bool>,2> cancellation_seen{};
 std::atomic<bool> peer_waiting{false},peer_observed{false},injected{false},unexpected{false};
 explicit FaultProbe(Kind k,U at=0):kind(k),trigger(at){}
 void after_pass(std::size_t i,U passes,const std::atomic<bool>&failure){
  if(i>=completed.size()){unexpected.store(true);throw std::logic_error("fault probe requires two workers");}
  completed[i].store(passes);
  if(kind!=Kind::pass_failure||passes!=trigger)return;
  const auto until=std::chrono::steady_clock::now()+std::chrono::seconds(1);
  if(i==0){
   while(!peer_waiting.load()){
    if(failure.load()||std::chrono::steady_clock::now()>=until){
     unexpected.store(true);throw std::runtime_error("fault peer did not arrive");
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(1));
   }
   injected.store(true);
   throw std::runtime_error("injected worker failure");
  }
  peer_waiting.store(true);
  while(!failure.load()){
   if(std::chrono::steady_clock::now()>=until){
    unexpected.store(true);throw std::runtime_error("fault not published");
   }
   std::this_thread::sleep_for(std::chrono::milliseconds(1));
  }
  peer_observed.store(true);
 }
};
// Set only in the serial test driver before creating workers; clear after join.
static FaultProbe* fault_probe=nullptr;
#endif
struct alignas(128) WorkerResult{
 U passes=0,elapsed_ns=0,count=0,hash=0;
 int begin_cpu=-1,end_cpu=-1;
 bool valid=false;
};
namespace {
constexpr U ns_per_second=1000000000ULL;
constexpr U max_limit=10000000ULL;
constexpr U contest_limit=1000000ULL;
constexpr U smoke_min_ns=10000000ULL,smoke_max_ns=2ULL*ns_per_second;
constexpr U contest_min_ns=5ULL*ns_per_second,contest_max_ns=30ULL*ns_per_second;

U unsigned_ascii(std::string_view text,U maximum,const char* field){
 if(text.empty())throw std::runtime_error(std::string(field)+": expected unsigned ASCII digits");
 U value=0;
 for(char c:text){
  if(c<'0'||c>'9')throw std::runtime_error(std::string(field)+": expected unsigned ASCII digits");
  U digit=static_cast<U>(c-'0');
  if(value>maximum/10||(value==maximum/10&&digit>maximum%10))
   throw std::runtime_error(std::string(field)+": value exceeds permitted bound");
  value=value*10+digit;
 }
 return value;
}

U exact_duration_ns(std::string_view text,U minimum,U maximum){
 const auto point=text.find('.');
 const auto whole=point==std::string_view::npos?text:text.substr(0,point);
 U seconds=unsigned_ascii(whole,maximum/ns_per_second,"seconds");
 U fraction=0;
 if(point!=std::string_view::npos){
  const auto digits=text.substr(point+1);
  if(digits.empty()||digits.size()>9)throw std::runtime_error("seconds: fraction must contain 1..9 ASCII digits");
  fraction=unsigned_ascii(digits,ns_per_second-1,"seconds fraction");
  for(std::size_t i=digits.size();i<9;++i)fraction*=10;
 }
 const U ns=seconds*ns_per_second+fraction;
 if(ns<minimum||ns>maximum)throw std::runtime_error("seconds: outside permitted interval");
 return ns;
}


std::vector<int> parse_cpus(std::string_view spec){
 auto allowed=dynamic_affinity::read_allowed();return dynamic_affinity::parse(spec,allowed);
}

bool launch_mode(std::string_view mode){
 if(mode=="launch")return true;
 if(mode=="barrier")return false;
 throw std::runtime_error("timing mode: expected barrier or launch");
}

void test_cli_parser(){
 struct Good{std::string_view text;U minimum,maximum,expected;};
 const Good good[]={
  {"0.01",smoke_min_ns,smoke_max_ns,10000000ULL},
  {"0.125",smoke_min_ns,smoke_max_ns,125000000ULL},
  {"2.000000000",smoke_min_ns,smoke_max_ns,2000000000ULL},
  {"0005.000000001",contest_min_ns,contest_max_ns,5000000001ULL},
  {"30",contest_min_ns,contest_max_ns,30000000000ULL}
 };
 for(const auto& item:good)if(exact_duration_ns(item.text,item.minimum,item.maximum)!=item.expected)
  throw std::logic_error("duration positive parser self-test");
 const std::string_view bad_u[]={"","-0","-18446744073709551615","+5"," 4","4 ","0x100000","1000000garbage","18446744073709551616","10000001","1.0"};
 for(auto token:bad_u){
  bool rejected=false;try{static_cast<void>(unsigned_ascii(token,max_limit,"limit"));}catch(const std::runtime_error&){rejected=true;}
  if(!rejected)throw std::logic_error("unsigned rejection self-test");
 }
 for(auto token:{std::string_view(""),std::string_view("-5"),std::string_view("+5"),std::string_view(" 5"),std::string_view("5 "),std::string_view("5.0sec"),std::string_view("1nan"),std::string_view("5e0"),std::string_view("0x5p0"),std::string_view("NaN"),std::string_view("inf"),std::string_view("0"),std::string_view("0.0000000001"),std::string_view("5."),std::string_view(".5"),std::string_view("1.0.0"),std::string_view("30.000000001")}){
  bool rejected=false;try{static_cast<void>(exact_duration_ns(token,1,contest_max_ns));}catch(const std::runtime_error&){rejected=true;}
  if(!rejected)throw std::logic_error("duration rejection self-test");
 }
 for(auto token:{std::string_view("4.999999999"),std::string_view("30.000000001")}){
  bool rejected=false;try{static_cast<void>(exact_duration_ns(token,contest_min_ns,contest_max_ns));}catch(const std::runtime_error&){rejected=true;}
  if(!rejected)throw std::logic_error("contest duration rejection self-test");
 }
 for(auto token:{std::string_view("0.009999999"),std::string_view("2.000000001")}){
  bool rejected=false;try{static_cast<void>(exact_duration_ns(token,smoke_min_ns,smoke_max_ns));}catch(const std::runtime_error&){rejected=true;}
  if(!rejected)throw std::logic_error("smoke duration rejection self-test");
 }
 auto allowed=dynamic_affinity::read_allowed();
 const int first=allowed.ids().front();
 const auto token=std::to_string(first);
 if(parse_cpus(token)!=std::vector<int>{first})throw std::logic_error("valid cpu parser self-test");
 const std::vector<std::string> bad_cpus={"",","+token,token+",",token+",,"+token,
   token+","+token,"+"+token,"-"+token," "+token,token+" ",token+"extra",
   std::to_string(dynamic_affinity::max_mask_bits),"0x"+token};
 for(const auto& bad:bad_cpus){
  bool rejected=false;try{static_cast<void>(parse_cpus(bad));}catch(const std::exception&){rejected=true;}
  if(!rejected)throw std::logic_error("CPU list rejection self-test");
 }
 if(!launch_mode("launch")||launch_mode("barrier"))throw std::logic_error("timing mode positive self-test");
 bool rejected=false;try{static_cast<void>(launch_mode("anything"));}catch(const std::runtime_error&){rejected=true;}
 if(!rejected)throw std::logic_error("timing mode rejection self-test");
}
} // namespace

struct RunRecord {U passes,elapsed_ns,primes;std::size_t workers;};
static constexpr std::size_t max_entry_workers=256;

static void admit_entry(std::size_t workers,U bitmap,std::size_t mask_bytes,bool contest){
 if(!workers||workers>max_entry_workers||(!contest&&workers>2))throw std::length_error("worker count outside entry policy");
 struct rlimit lim{};
 if(getrlimit(RLIMIT_AS,&lim)!=0)throw std::runtime_error("RLIMIT_AS");
 U cap=64*dynamic_affinity::gib;
 if(lim.rlim_cur!=RLIM_INFINITY)cap=std::min(cap,static_cast<U>(lim.rlim_cur));
 if(getrlimit(RLIMIT_NPROC,&lim)!=0)throw std::runtime_error("RLIMIT_NPROC");
 if(lim.rlim_cur!=RLIM_INFINITY&&workers>=lim.rlim_cur)throw std::length_error("worker count exceeds process limit");
 static_cast<void>(dynamic_affinity::estimate(workers,bitmap,dynamic_affinity::default_stack(),mask_bytes,cap,2*dynamic_affinity::gib));
}
static RunRecord run_multi(U n,U requested_ns,const std::vector<int>&cpus,bool launch_boundary,bool contest){
 using Clock=std::chrono::steady_clock;
 static_assert(Clock::is_steady);
 auto allowed=dynamic_affinity::read_allowed();
 dynamic_affinity::validate(cpus,allowed);
 if(contest){
  if(n!=contest_limit||!launch_boundary||requested_ns<contest_min_ns||requested_ns>contest_max_ns)
   throw std::runtime_error("contest requires fixed limit, launch boundary, and 5..30 seconds");
 }else if(n>max_limit||requested_ns<smoke_min_ns||requested_ns>smoke_max_ns)
  throw std::runtime_error("smoke outside permitted bound");
 const U bitmap=n/30+(n%30!=0);
 admit_entry(cpus.size(),bitmap,allowed.bytes(),contest);
 const auto a=oracle(n);const U expected=std::count(a.begin(),a.end(),B(1));
 const auto duration=std::chrono::ceil<Clock::duration>(std::chrono::nanoseconds(static_cast<std::int64_t>(requested_ns)));
 if(duration<=Clock::duration::zero())throw std::runtime_error("clock duration is not positive");
 Clock::time_point launch,start,deadline;
 auto completion=[&]()noexcept{start=Clock::now();deadline=(launch_boundary?launch:start)+duration;};
 using Barrier=std::barrier<decltype(completion)>;
 if(cpus.size()>=static_cast<std::size_t>(Barrier::max()))throw std::length_error("barrier cohort bound");
 Barrier gate(static_cast<std::ptrdiff_t>(cpus.size()+1),completion);

 std::atomic<bool> failure{false};
 std::vector<WorkerResult> results(cpus.size());
 std::vector<std::optional<Sieve>> finals(cpus.size());
 std::vector<std::thread> workers;workers.reserve(cpus.size());
 if(dynamic_affinity::read_allowed().ids()!=allowed.ids())throw std::runtime_error("allowed CPU mask changed before launch");
 launch=Clock::now();
 try{for(std::size_t i=0;i<cpus.size();++i){
#if defined(PRIMELAB_CANCELLATION_TEST)
  if(fault_probe&&fault_probe->kind==FaultProbe::Kind::thread_creation&&i==1){
   fault_probe->injected.store(true);
   throw std::runtime_error("injected thread creation failure");
  }
#endif
  workers.emplace_back([&,i]{
   bool pinned=false;
   try{dynamic_affinity::pin_current(cpus[i],allowed.bits());pinned=true;}catch(...){failure.store(true);}
#if defined(PRIMELAB_CANCELLATION_TEST)
   if(fault_probe&&fault_probe->kind==FaultProbe::Kind::affinity&&i==0){
    fault_probe->injected.store(true);pinned=false;
   }
#endif
   if(!pinned)failure.store(true);
   results[i].begin_cpu=sched_getcpu();
   if(results[i].begin_cpu!=cpus[i])failure.store(true);
   gate.arrive_and_wait();
   auto& final=finals[i];
   const auto cancelled=[&]()noexcept{
    if(!failure.load())return false;
#if defined(PRIMELAB_CANCELLATION_TEST)
    if(fault_probe&&i<fault_probe->cancellation_seen.size())fault_probe->cancellation_seen[i].store(true);
#endif
    return true;
   };
   if(cancelled())return;
   try{
    U passes=0;Clock::time_point end;
    if(Clock::now()>=deadline)throw std::runtime_error("launch consumed entire interval");
    for(;;){
     // A peer failure cancels at the next completed-pass boundary. At most
     // one pass already in flight may finish; never publish partial results.
     if(cancelled())return;
     // Destroy/reconstruct the class in its own fixed optional slot, inside
    // the interval. Its owned bitmap and scratch are freshly initialized on
    // every construction. No Sieve is copied or moved between iterations.
    final.emplace(n,true);
    observe_faithful_cpp(final->bytes(),final->bitmap_bytes);
    dynamic_affinity::advance_pass(passes);end=Clock::now();
#if defined(PRIMELAB_CANCELLATION_TEST)
     if(fault_probe)fault_probe->after_pass(i,passes,failure);
#endif
     if(end>=deadline){if(cancelled())return;break;}
    }
 #if defined(PRIMELAB_CANCELLATION_TEST)
   // Test the exact retained final state, rather than a reconstructed result.
   if(fault_probe&&fault_probe->kind==FaultProbe::Kind::final_mutation&&i==0){
    if(n<7)throw std::logic_error("mutation requires represented prime");
    final->bytes()[7/30]^=B(1u<<rank[7%30]);
    fault_probe->injected.store(true);
   }
#endif
   results[i].passes=passes;
    const auto elapsed=std::chrono::duration_cast<std::chrono::nanoseconds>(end-start).count();
    if(elapsed<0)throw std::runtime_error("negative worker duration");
    results[i].elapsed_ns=static_cast<U>(elapsed);
    results[i].hash=observation_faithful_cpp();
    results[i].end_cpu=sched_getcpu();
    dynamic_affinity::Mask actual_mask(allowed.bits());
    if(pthread_getaffinity_np(pthread_self(),actual_mask.bytes(),actual_mask.raw())!=0||
       actual_mask.count()!=1||!actual_mask.contains(cpus[i]))throw std::runtime_error("worker affinity drift");
   }catch(...){failure.store(true);}
  });
 }}catch(...){
  failure.store(true);
  for(std::size_t missing=workers.size();missing<cpus.size();++missing){gate.arrive_and_drop();}
 }
 gate.arrive_and_wait();
 for(auto&worker:workers)worker.join();
 const auto joined=Clock::now();
 if(failure.load())throw std::runtime_error("worker affinity/validation failure");
 if(dynamic_affinity::read_allowed().ids()!=allowed.ids())throw std::runtime_error("allowed CPU mask changed at join");
 U passes=0,max_ns=0;
 for(std::size_t i=0;i<results.size();++i){
  auto&r=results[i];
  if(finals[i]){
   r.count=verify(*finals[i],a);
   const auto finish=start+std::chrono::nanoseconds(r.elapsed_ns);
   r.valid=(r.count==expected&&r.end_cpu==cpus[i]&&finish>=deadline);
  }
  if(!r.valid||!r.passes)throw std::runtime_error("missing worker result");
  passes=dynamic_affinity::add(passes,r.passes);max_ns=std::max(max_ns,r.elapsed_ns);
 }
 const auto last=start+std::chrono::nanoseconds(max_ns);
 const auto ns=[](auto d){return std::chrono::duration_cast<std::chrono::nanoseconds>(d).count();};
 const auto launch_ns=ns(start-launch),join_ns=ns(joined-last),outer_ns=ns(joined-launch);
 if(launch_ns<0||join_ns<0||outer_ns!=launch_ns+static_cast<std::int64_t>(max_ns)+join_ns)throw std::runtime_error("timing boundary inconsistent");
 const U elapsed_ns=launch_boundary?static_cast<U>(outer_ns):max_ns;
 if(elapsed_ns<requested_ns)throw std::runtime_error("timed cohort shorter than requested");
 return {passes,elapsed_ns,expected,cpus.size()};
}
// The contest entry has no controller, capture file, or provider permit.
// Diagnostics are never leaderboard lines. Only actual >=5s results emit the
// upstream semicolon format; fail before emitting on any invalid cohort.
static std::string format_race(const RunRecord&r){
 if(r.elapsed_ns<contest_min_ns||!r.passes||!r.workers||r.workers>max_entry_workers||r.primes!=78498)
  throw std::runtime_error("not a completed contest result");
 std::ostringstream out;out.imbue(std::locale::classic());
 out<<"blisspixel_product_tail;"<<r.passes<<';'<<r.elapsed_ns/ns_per_second<<'.'
    <<std::setfill('0')<<std::setw(9)<<r.elapsed_ns%ns_per_second<<';'<<r.workers
    <<";algorithm=other,faithful=yes,bits=1\n";
 if(!out)throw std::runtime_error("result format failed");
 return out.str();
}
static std::vector<int> choose_cpus(std::size_t n){
 auto allowed=dynamic_affinity::read_allowed();
 if(!n||n>max_entry_workers||n>allowed.count())throw std::length_error("requested workers unavailable");
 std::vector<int> cpus;
 try{cpus=entry_topology::physical_order(allowed,n);}
 catch(const std::bad_alloc&){throw;}
 catch(const std::exception&){cpus=allowed.ids();cpus.resize(n);}
 const auto latest=dynamic_affinity::read_allowed();
 if(latest.ids()!=allowed.ids())throw std::runtime_error("allowed mask changed during CPU planning");
 dynamic_affinity::validate(cpus,latest,max_entry_workers);return cpus;
}
static std::string race_count(std::size_t n){
 return format_race(run_multi(contest_limit,contest_min_ns,choose_cpus(n),true,true));
}
static void publish(const std::string&out){
 std::cout<<out;std::cout.flush();if(!std::cout)throw std::runtime_error("result write failed");
}
int main(int argc,char**argv){try{
 if(argc==2&&std::string_view(argv[1])=="test"){test();return 0;}
 if(argc==2&&std::string_view(argv[1])=="test-cli"){
  test_cli_parser();
  const RunRecord example{7,5000000001ULL,78498,1};
  if(format_race(example)!="blisspixel_product_tail;7;5.000000001;1;algorithm=other,faithful=yes,bits=1\n")throw std::logic_error("format self-test");
  bool rejected=false;try{static_cast<void>(format_race({7,4999999999ULL,78498,1}));}catch(const std::exception&){rejected=true;}
  if(!rejected)throw std::logic_error("under-duration format accepted");
  std::cout<<"PASS strict CLI/format controls\n";std::cout.flush();if(!std::cout)throw std::runtime_error("test-cli diagnostic write failed");return 0;
 }
 if(argc==5&&std::string_view(argv[1])=="smoke"){
  const U n=unsigned_ascii(argv[2],max_limit,"limit");
  const U ns=exact_duration_ns(argv[3],smoke_min_ns,smoke_max_ns);
  const auto cpus=parse_cpus(argv[4]);
  const auto r=run_multi(n,ns,cpus,true,false);
  std::cerr<<"local correctness smoke: workers="<<r.workers<<" primes="<<r.primes<<" passes="<<r.passes<<" elapsed_ns="<<r.elapsed_ns<<'\n';
  std::cerr.flush();if(!std::cerr)throw std::runtime_error("smoke diagnostic write failed");return 0;
 }
 if(argc==4&&std::string_view(argv[1])=="flags"){
  const auto mode=std::string_view(argv[2]);
  if(mode!="compiled"&&mode!="direct")throw std::runtime_error("invalid flags mode");
  const auto n=unsigned_ascii(argv[3],max_limit,"limit");auto state=run(n,mode=="compiled");
  std::array<char,4096> block{};
  for(U offset=0;offset<=n;){
   auto count=static_cast<std::size_t>(std::min<U>(n-offset+1,block.size()));
   for(std::size_t j=0;j<count;++j)block[j]=static_cast<char>(state.prime(offset+j));
   std::cout.write(block.data(),static_cast<std::streamsize>(count));offset+=count;
  }
  std::cout.flush();if(!std::cout)throw std::runtime_error("flags write failed");return 0;
 }
 if(argc==3&&std::string_view(argv[1])=="--threads"){
  const auto requested=std::string_view(argv[2]);
  const auto available=std::min(max_entry_workers,dynamic_affinity::read_allowed().count());
  const auto n=requested=="all"?available:static_cast<std::size_t>(unsigned_ascii(requested,max_entry_workers,"threads"));
  publish(race_count(n));return 0;
 }
 if(argc==3&&std::string_view(argv[1])=="--cpus"){
  const auto cpus=parse_cpus(argv[2]);
  publish(format_race(run_multi(contest_limit,contest_min_ns,cpus,true,true)));return 0;
 }
 if(argc!=1)throw std::runtime_error("usage: PrimeProduct [--threads N|all | --cpus LIST | test | test-cli | smoke N seconds CPU,... | flags compiled|direct N]");
 const auto available=std::min(max_entry_workers,dynamic_affinity::read_allowed().count());
 auto out=race_count(1);if(available>1)out+=race_count(available);
 publish(out);return 0;
 }catch(const std::exception&e){std::cerr<<"error: "<<e.what()<<'\n';return 1;}
 catch(...){std::cerr<<"error: unexpected failure\n";return 1;}
}
