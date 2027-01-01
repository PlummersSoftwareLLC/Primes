#pragma once
// Private Linux affinity research prototype. No external dependencies.
#include <sched.h>
#include <pthread.h>
#include <sys/resource.h>
#include <cerrno>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <memory>
#include <stdexcept>
#include <system_error>
#include <string_view>
#include <string>
#include <vector>
#include <set>
#include <map>
#include <tuple>
#include <algorithm>

namespace dynamic_affinity {
using U=std::uint64_t;
constexpr std::size_t max_mask_bits=1u<<20;
constexpr std::size_t max_plan_workers=8192;
// Legacy research helper only; the standalone entry uses admit_entry() with
// its separate 256-worker resource bound. This helper is not called there.
// Research-only native execution: larger cohorts are never admitted until
// host/cgroup pids, memory, RLIMIT and thermal admission are independently verified.
// max_plan_workers is only a synthetic planner resource bound, not spawn authority.
constexpr std::size_t max_native_workers=2;
constexpr U gib=1ULL<<30;
struct MaskFree{void operator()(cpu_set_t*p)const noexcept{CPU_FREE(p);}};
class Mask {
 std::size_t bits_,bytes_;
 std::unique_ptr<cpu_set_t,MaskFree> ptr_;
 static std::size_t checked(std::size_t n){if(!n||n>max_mask_bits)throw std::length_error("CPU mask policy bound");return n;}
public:
 explicit Mask(std::size_t bits):bits_(checked(bits)),bytes_(CPU_ALLOC_SIZE(static_cast<int>(bits_))),ptr_(CPU_ALLOC(static_cast<int>(bits_))){
  if(!ptr_)throw std::bad_alloc{};
  CPU_ZERO_S(bytes_,ptr_.get());
 }
 Mask(Mask&& other)noexcept:bits_(other.bits_),bytes_(other.bytes_),ptr_(std::move(other.ptr_)){other.bits_=other.bytes_=0;}
 Mask&operator=(Mask&& other)noexcept{
  if(this!=&other){bits_=other.bits_;bytes_=other.bytes_;ptr_=std::move(other.ptr_);other.bits_=other.bytes_=0;}return *this;
 }
 Mask(const Mask&)=delete;Mask&operator=(const Mask&)=delete;
 std::size_t bits()const noexcept{return bits_;}
 std::size_t bytes()const noexcept{return bytes_;}
 cpu_set_t* raw()noexcept{return ptr_.get();}
 const cpu_set_t* raw()const noexcept{return ptr_.get();}
 bool contains(int id)const noexcept{return ptr_&&id>=0&&static_cast<std::size_t>(id)<bits_&&CPU_ISSET_S(id,bytes_,ptr_.get());}
 void set(int id){if(id<0||static_cast<std::size_t>(id)>=bits_)throw std::out_of_range("CPU outside allocated mask");CPU_SET_S(id,bytes_,ptr_.get());}
 std::size_t count()const noexcept{return ptr_?static_cast<std::size_t>(CPU_COUNT_S(bytes_,ptr_.get())):0;}
 std::vector<int> ids()const{
  std::vector<int> out;out.reserve(count());
  for(std::size_t i=0;i<bits_;++i)if(contains(static_cast<int>(i)))out.push_back(static_cast<int>(i));
  return out;
 }
};
template<class Get>
Mask read_with(Get get,std::size_t start=128){
 for(std::size_t bits=start;;){
  Mask allowed(bits);
  const int code=get(allowed.bytes(),allowed.raw());
  if(!code){
   if(!allowed.count()||allowed.ids().size()!=allowed.count())throw std::runtime_error("empty/out-of-policy allowed mask");
   return allowed;
  }
  if(code!=EINVAL)throw std::system_error(code,std::generic_category(),"sched_getaffinity");
  if(bits>=max_mask_bits)throw std::length_error("kernel mask exceeds CPU policy");
  bits=std::min(max_mask_bits,bits*2);
 }
}
inline Mask read_allowed(){return read_with([](std::size_t n,cpu_set_t*p){return sched_getaffinity(0,n,p)==0?0:errno;});}
inline void validate(const std::vector<int>& ids,const Mask& allowed,std::size_t limit=max_plan_workers){
 if(!limit||limit>max_plan_workers||ids.empty()||ids.size()>limit)throw std::length_error("CPU count outside policy");
 std::set<int> seen;
 for(int id:ids)if(!allowed.contains(id)||!seen.insert(id).second)throw std::runtime_error("invalid/duplicate/disallowed CPU");
}
inline std::vector<int> parse(std::string_view text,const Mask&allowed,std::size_t limit=max_plan_workers){
 if(!limit||limit>max_plan_workers||text.empty()||text.size()>limit*8)throw std::length_error("CPU list outside policy");
 std::vector<int> result;
 std::size_t offset=0;
 while(true){
  const auto comma=text.find(',',offset);
  const auto part=comma==std::string_view::npos?text.substr(offset):text.substr(offset,comma-offset);
  if(part.empty()||part.size()>7)throw std::runtime_error("CPU id must be unsigned ASCII");
  U id=0;
  for(char ch:part){
   if(ch<'0'||ch>'9')throw std::runtime_error("CPU id must be unsigned ASCII");
   U digit=static_cast<U>(ch-'0');
   if(id>(max_mask_bits-1-digit)/10)throw std::out_of_range("CPU id policy overflow");
   id=id*10+digit;
  }
  if(result.size()>=limit)throw std::length_error("CPU count outside policy");
  result.push_back(static_cast<int>(id));
  if(comma==std::string_view::npos)break;
  offset=comma+1;
 }
 validate(result,allowed,limit);return result;
}
template<class Set,class Get>
void pin_with(int id,std::size_t bits,Set set,Get get){
 Mask want(bits),actual(bits);want.set(id);
 int code=set(want.bytes(),want.raw());if(code)throw std::system_error(code,std::generic_category(),"pthread_setaffinity_np");
 code=get(actual.bytes(),actual.raw());if(code)throw std::system_error(code,std::generic_category(),"pthread_getaffinity_np");
 if(actual.count()!=1||!actual.contains(id))throw std::runtime_error("affinity readback not exact singleton");
}
inline void pin_current(int id,std::size_t bits){
 pin_with(id,bits,[](std::size_t n,const cpu_set_t*p){return pthread_setaffinity_np(pthread_self(),n,p);},
                  [](std::size_t n,cpu_set_t*p){return pthread_getaffinity_np(pthread_self(),n,p);});
}
struct Topology {int cpu,package,die,core,numa;std::vector<int> siblings;bool operator==(const Topology&)const=default;};
using CoreKey=std::tuple<int,int,int,int>;
// Pure planner: trust no missing or inconsistent topology; caller may use
// explicit CPU list when guest does not expose topology. No task spawning.
inline std::vector<int> physical_first(const Mask&allowed,const std::vector<Topology>& rows,std::size_t count){
 if(!count||count>max_plan_workers||count>allowed.count()||rows.size()!=allowed.count()||rows.size()>max_plan_workers)
  throw std::length_error("topology cardinality");
 std::map<CoreKey,std::vector<int>> groups;
 std::map<int,const Topology*> byid;
 std::map<std::tuple<int,int,int>,int> core_node;
 for(const auto&r:rows){
  if(!allowed.contains(r.cpu)||r.package<0||r.die<0||r.core<0||r.numa<0||!byid.emplace(r.cpu,&r).second)
   throw std::runtime_error("invalid/missing topology");
  const auto [cn,inserted]=core_node.emplace(std::make_tuple(r.package,r.die,r.core),r.numa);
  if(!inserted&&cn->second!=r.numa)throw std::runtime_error("physical core crosses NUMA identity");
  groups[{r.numa,r.package,r.die,r.core}].push_back(r.cpu);
 }
 std::map<int,std::vector<const std::vector<int>*>> nodes;
 std::map<int,CoreKey> sibling_owner;
 for(auto&[key,g]:groups){
  std::sort(g.begin(),g.end());
  std::set<int> full_group;
  bool first=true;
  for(int id:g){
   std::set<int> seen;
   for(int s:byid.at(id)->siblings){
    if(s<0||static_cast<std::size_t>(s)>=max_mask_bits||!seen.insert(s).second)throw std::runtime_error("invalid sibling list");
   }
   std::vector<int> intersect;for(int s:seen)if(allowed.contains(s))intersect.push_back(s);
   if(intersect!=g)throw std::runtime_error("nonreciprocal/conflicting sibling group");
   if(first){full_group=seen;first=false;}
   else if(seen!=full_group)throw std::runtime_error("contradictory full sibling membership");
  }
  for(int s:full_group){
   const auto [owner,inserted]=sibling_owner.emplace(s,key);
   if(!inserted&&owner->second!=key)throw std::runtime_error("sibling claimed by distinct physical groups");
  }
  nodes[std::get<0>(key)].push_back(&g);
 }
 std::vector<const std::vector<int>*> order;
 for(std::size_t i=0;order.size()<groups.size();++i)for(auto&[node,queue]:nodes){
  (void)node;if(i<queue.size())order.push_back(queue[i]);
 }
 std::vector<int> result;result.reserve(count);
 for(std::size_t layer=0;result.size()<count;++layer)for(const auto*g:order){
  if(layer<g->size()){result.push_back((*g)[layer]);if(result.size()==count)break;}
 }
 validate(result,allowed);return result;
}
inline void advance_pass(U&n){if(n==std::numeric_limits<U>::max())throw std::overflow_error("worker pass count overflow");++n;}
inline U add(U a,U b){if(b>std::numeric_limits<U>::max()-a)throw std::overflow_error("resource sum");return a+b;}
inline U mul(U a,U b){if(a&&b>std::numeric_limits<U>::max()/a)throw std::overflow_error("resource product");return a*b;}
struct Estimate{U virtual_bytes,resident_proxy_bytes;};
// Conservative arithmetic estimate, not OS guarantee: per-thread default
// stack reservation + two bitmap allocations + scratch/result/mask slack.
// Actual pids/cgroup/available memory/thermal policy require separate gates.
inline Estimate estimate(std::size_t workers,U bitmap,U stack,U mask_bytes,U virtual_cap,U resident_cap){
 if(!workers||workers>max_plan_workers||!stack||!virtual_cap||!resident_cap)throw std::length_error("resource admission");
 const U resident_per=add(add(mul(bitmap,2),mul(mask_bytes,2)),65536);
 const U resident=mul(workers,resident_per);
 const U virt=add(resident,mul(workers,stack));
 if(virt>virtual_cap||resident>resident_cap)throw std::length_error("resource cap exceeded");
 return {virt,resident};
}
inline U default_stack(){
 pthread_attr_t attr;int rc=pthread_attr_init(&attr);if(rc)throw std::system_error(rc,std::generic_category(),"pthread_attr_init");
 std::size_t bytes=0;rc=pthread_attr_getstacksize(&attr,&bytes);const int done=pthread_attr_destroy(&attr);
 if(rc||done)throw std::system_error(rc?rc:done,std::generic_category(),"pthread stack attributes");
 return bytes;
}
inline Estimate admit_native(std::size_t workers,U bitmap,U mask_bytes){
 if(!workers||workers>max_native_workers)
  throw std::length_error("native research limited to 1..2 workers: larger cohorts require verified cgroup/pids/RLIMIT/memory admission");
 struct rlimit lim{};if(getrlimit(RLIMIT_AS,&lim)!=0)throw std::system_error(errno,std::generic_category(),"RLIMIT_AS");
 U cap=64*gib;if(lim.rlim_cur!=RLIM_INFINITY)cap=std::min(cap,static_cast<U>(lim.rlim_cur));
 return estimate(workers,bitmap,default_stack(),mask_bytes,cap,2*gib);
}
} // namespace dynamic_affinity
