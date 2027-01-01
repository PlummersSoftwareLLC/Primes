#pragma once
// Read-only Linux topology; unavailable/inconsistent evidence uses explicit allowed-ID order.
#include "dynamic-affinity.hpp"
#include <filesystem>
#include <fstream>
#include <climits>
namespace entry_topology{
using namespace dynamic_affinity;
namespace fs=std::filesystem;
static U ascii(std::string_view s,U max){
 if(s.empty())throw std::runtime_error("empty topology integer");
 U v=0;for(char c:s){if(c<'0'||c>'9')throw std::runtime_error("non-ASCII topology integer");U d=static_cast<U>(c-'0');if(d>max||v>(max-d)/10)throw std::out_of_range("topology integer overflow");v=v*10+d;}return v;
}
static std::vector<int> cpulist(std::string_view s){
 if(s.empty()||s.size()>max_plan_workers*16)throw std::length_error("sibling text bound");
 std::set<int> out;std::size_t at=0;
 for(;;){
  auto comma=s.find(',',at);auto term=s.substr(at,comma==s.npos?s.npos:comma-at);
  auto dash=term.find('-');
  U first=ascii(term.substr(0,dash),max_mask_bits-1),last=first;
  if(dash!=term.npos)last=ascii(term.substr(dash+1),max_mask_bits-1);
  if(last<first||last-first>=max_plan_workers)throw std::length_error("bad sibling range");
  for(U v=first;v<=last;++v){
   if(out.size()==max_plan_workers||!out.insert(static_cast<int>(v)).second)throw std::runtime_error("duplicate/excess sibling ID");
  }
  if(comma==s.npos)break;
  at=comma+1;
 }
 return {out.begin(),out.end()};
}
template<class Attr,class Nodes>
static std::vector<Topology> discover(const Mask&allowed,Attr attr,Nodes nodes){
 if(!allowed.count()||allowed.count()>max_plan_workers)throw std::length_error("allowed topology cardinality");
 std::vector<Topology> rows;rows.reserve(allowed.count());
 for(int id:allowed.ids()){
  const auto node=nodes(id);
  if(node.size()!=1||node[0]<0)throw std::runtime_error("missing/ambiguous NUMA membership");
  int package=static_cast<int>(ascii(attr(id,"physical_package_id"),INT_MAX));
  int die=static_cast<int>(ascii(attr(id,"die_id"),INT_MAX));
  int core=static_cast<int>(ascii(attr(id,"core_id"),INT_MAX));
  rows.push_back({id,package,die,core,node[0],cpulist(attr(id,"thread_siblings_list"))});
 }
 // Validate complete reciprocal topology before returning any inferred plan.
 static_cast<void>(physical_first(allowed,rows,1));return rows;
}
static std::string read_attr(int id,std::string_view name){
 fs::path p=fs::path("/sys/devices/system/cpu")/("cpu"+std::to_string(id))/"topology"/std::string(name);
 std::ifstream f(p);if(!f)throw std::runtime_error("topology attribute unavailable: "+std::string(name));
 std::string value;char ch;
 while(f.get(ch)){if(value.size()==max_plan_workers*16)throw std::length_error("topology attribute bound");value.push_back(ch);}
 if(f.bad())throw std::runtime_error("topology read failed");
 if(!value.empty()&&value.back()=='\n')value.pop_back();
 return value;
}
static std::vector<int> read_nodes(int id){
 fs::path p=fs::path("/sys/devices/system/cpu")/("cpu"+std::to_string(id));
 std::vector<int> out;
 for(const auto&e:fs::directory_iterator(p)){
  auto name=e.path().filename().string();
  if(name.starts_with("node"))out.push_back(static_cast<int>(ascii(std::string_view(name).substr(4),INT_MAX)));
 }
 return out;
}
inline std::vector<int> physical_order(const Mask& allowed,std::size_t n){
 const auto rows=discover(allowed,read_attr,read_nodes);
 const auto after=read_allowed();
 if(after.ids()!=allowed.ids()||discover(after,read_attr,read_nodes)!=rows)
  throw std::runtime_error("topology changed during discovery");
 return physical_first(allowed,rows,n);
}
} // namespace entry_topology
