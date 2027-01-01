// Separate observer translation unit; compile without LTO.
#include <cstddef>
#include <cstdint>
namespace {
thread_local volatile std::uint64_t state{};
thread_local std::size_t cursor{};
}
void observe_faithful_cpp(const std::uint8_t*data,std::size_t bytes){
 if(!bytes)return;
 if(cursor>=bytes)cursor=0;
 const std::uint64_t old=state;
 state=(old<<7|old>>57)^data[cursor]^static_cast<std::uint64_t>(cursor);
 ++cursor;
}
std::uint64_t observation_faithful_cpp(){return state;}
