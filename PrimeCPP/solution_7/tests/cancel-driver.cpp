// Separate fault-injection driver for the private multicore cancellation successor.
// Build only this test translation unit with the probe; use the exact TLS observer.
#define PRIMELAB_CANCELLATION_TEST
#define main archived_experiment_main
#include "PrimeProduct.cpp"
#undef main

namespace {
void require(bool ok,const char* what){if(!ok)throw std::logic_error(what);}
struct Capture{
 std::ostringstream out,err;
 std::streambuf* old_out;
 std::streambuf* old_err;
 Capture():old_out(std::cout.rdbuf(out.rdbuf())),old_err(std::cerr.rdbuf(err.rdbuf())){}
 ~Capture(){std::cout.rdbuf(old_out);std::cerr.rdbuf(old_err);}
 Capture(const Capture&)=delete;
 Capture& operator=(const Capture&)=delete;
};
struct ScopeProbe{
 explicit ScopeProbe(FaultProbe& probe){require(fault_probe==nullptr,"probe already set");fault_probe=&probe;}
 ~ScopeProbe(){fault_probe=nullptr;}
 ScopeProbe(const ScopeProbe&)=delete;
 ScopeProbe& operator=(const ScopeProbe&)=delete;
};

void tls_observer_test(){
 require(observation_faithful_cpp()==0,"test main observer must begin empty");
 const std::array<std::array<B,2>,2> words{{{17,31},{101,211}}};
 std::array<U,2> initial{},actual{};
 {
  std::jthread t0([&]{initial[0]=observation_faithful_cpp();observe_faithful_cpp(words[0].data(),2);observe_faithful_cpp(words[0].data(),2);actual[0]=observation_faithful_cpp();});
  std::jthread t1([&]{initial[1]=observation_faithful_cpp();observe_faithful_cpp(words[1].data(),2);observe_faithful_cpp(words[1].data(),2);actual[1]=observation_faithful_cpp();});
 }
 for(std::size_t i=0;i<words.size();++i){
  const U expected=(U(words[i][0])<<7)^U(words[i][1])^1;
  require(initial[i]==0&&actual[i]==expected,"TLS worker observer value mismatch");
 }
 require(observation_faithful_cpp()==0,"worker observer contaminated main thread");
}

std::vector<int> available_cpus(){
 auto out=dynamic_affinity::read_allowed().ids();if(out.size()>2)out.resize(2);return out;
}

void success_smoke(const std::vector<int>& cpus,bool launch_boundary){
 Capture capture;
 const auto r=run_multi(1000,launch_boundary?100000000ULL:20000000ULL,cpus,launch_boundary,false);
 require(capture.out.str().empty()&&capture.err.str().empty(),"unexpected output before result formatting");
 require(r.workers==cpus.size()&&r.primes==168&&r.passes>=cpus.size(),"invalid retained result");
 require(r.elapsed_ns>=(launch_boundary?100000000ULL:20000000ULL),"short timed smoke");

}

void final_mutation(const std::vector<int>& cpus){
 FaultProbe probe(FaultProbe::Kind::final_mutation);
 Capture capture;
 ScopeProbe guard(probe);
 bool rejected=false;
 try{run_multi(1000,20000000ULL,cpus,false,false);}
 catch(const std::logic_error&e){
  require(std::string(e.what())=="oracle mismatch n=1000 i=7","wrong final mutation rejection");
  rejected=true;
 }
 require(rejected&&probe.injected.load(),"actual final mutation not rejected");
 require(capture.out.str().empty(),"corrupt final emitted receipt");
}
void fault_case(FaultProbe::Kind kind,U trigger,const std::vector<int>& cpus,bool launch_boundary){
 require(cpus.size()==2,"fault tests require two allowed CPUs");
 FaultProbe probe(kind,trigger);
 Capture capture;
 ScopeProbe guard(probe);
 bool rejected=false;
 try{run_multi(1000,2000000000ULL,cpus,launch_boundary,false);}
 catch(const std::runtime_error& e){
  require(std::string(e.what())=="worker affinity/validation failure","unexpected failure category");
  rejected=true;
 }
 require(rejected,"injected failure accepted");
 require(capture.out.str().empty(),"failed cohort emitted a score");
 require(probe.injected.load(),"requested fault was not injected");
 require(!probe.unexpected.load(),"fault-test coordination timed out");
 if(kind==FaultProbe::Kind::pass_failure){
  require(probe.peer_waiting.load()&&probe.peer_observed.load(),"peer never observed failure");
  require(probe.completed[0].load()==trigger&&probe.completed[1].load()==trigger,"peer continued computing after synchronized failure");
  require(probe.cancellation_seen[1].load(),"peer did not stop at cancellation boundary");
 }else{
  require(probe.completed[0].load()==0&&probe.completed[1].load()==0,"admission failure started timed work");
  require(probe.cancellation_seen[0].load(),"existing worker failed to cancel");
  if(kind==FaultProbe::Kind::affinity)require(probe.cancellation_seen[1].load(),"second worker failed to cancel");
 }
}
} // namespace

int main(){try{
 tls_observer_test();
 std::cout<<"PASS exact TLS observer isolation (two threads plus main)\n";
 const auto cpus=available_cpus();
 success_smoke({cpus[0]},false);
 std::cout<<"PASS one-worker full-flags correctness smoke (not a benchmark)\n";
 if(cpus.size()<2){
  std::cout<<"SKIP two-worker cancellation controls: only one allowed CPU\n";
  return 0;
 }
 success_smoke(cpus,false);success_smoke(cpus,true);
 final_mutation(cpus);
 std::cout<<"PASS actual retained final mutation rejected, no receipt\n";
 std::cout<<"PASS two-worker full-flags correctness smokes, barrier and launch modes\n";
 fault_case(FaultProbe::Kind::pass_failure,1,cpus,false);
 fault_case(FaultProbe::Kind::pass_failure,4,cpus,true);
 fault_case(FaultProbe::Kind::thread_creation,0,cpus,false);
 fault_case(FaultProbe::Kind::affinity,0,cpus,false);
 std::cout<<"PASS four injected cohort failures: first pass, fourth pass, partial thread creation, affinity; no score, no peer overrun\n";
 return 0;
 }catch(const std::exception& e){std::cerr<<"FAIL "<<e.what()<<'\n';return 1;}
}
