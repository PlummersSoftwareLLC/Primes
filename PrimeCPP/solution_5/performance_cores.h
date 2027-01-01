#pragma once

#include <vector>

#if defined(__APPLE__)
#include <pthread/qos.h>
#include <sys/sysctl.h>
#elif defined(__linux__)
#include <sched.h>
#include <fstream>
#include <set>
#include <sstream>
#include <string>
#elif defined(_WIN32)
#ifndef NOMINMAX
#define NOMINMAX
#endif
#include <windows.h>
#endif

namespace performance
{
#if defined(__APPLE__)
// macOS chooses the actual cores. Size the worker pool for the fastest
// physical tier and tell the scheduler the benchmark is user-initiated.
using Target = qos_class_t;

inline std::vector<Target> targets()
{
    for (const char* key : {"hw.perflevel0.physicalcpu", "hw.physicalcpu"})
    {
        unsigned count = 0;
        size_t size = sizeof(count);
        if (sysctlbyname(key, &count, &size, nullptr, 0) == 0 && count)
            return std::vector<Target>(count, QOS_CLASS_USER_INITIATED);
    }
    return {};
}

inline bool apply(Target qos)
{
    return pthread_set_qos_class_self_np(qos, 0) == 0;
}

#elif defined(__linux__)
using Target = int;

// Linux exposes CPU lists as comma-separated numbers and ranges.
inline bool contains(const std::string& list, int cpu)
{
    std::istringstream input(list);
    int first;
    while (input >> first)
    {
        int last = first;
        if (input.peek() == '-')
        {
            input.get();
            if (!(input >> last))
                break;
        }
        if (first <= cpu && cpu <= last)
            return true;
        if (input.get() != ',')
            break;
    }
    return false;
}

inline std::vector<Target> targets()
{
    cpu_set_t allowed;
    if (sched_getaffinity(0, sizeof(allowed), &allowed) != 0)
        return {};

    // Intel hybrid PMUs expose the P-core list. On asymmetric ARM
    // systems the scheduler's capacity identifies the fastest cores.
    std::string performanceList;
    std::ifstream("/sys/bus/event_source/devices/cpu_core/cpus") >> performanceList;
    std::set<std::string> seen;
    std::vector<Target> result;
    unsigned best = 0;
    for (int cpu = 0; cpu < CPU_SETSIZE; ++cpu)
    {
        if (!CPU_ISSET(cpu, &allowed))
            continue;
        const auto path = "/sys/devices/system/cpu/cpu" + std::to_string(cpu);
        // All SMT siblings have the same list. Pick the first one
        // available to this process, including in restricted cpusets.
        std::string siblings;
        if (!(std::ifstream(path + "/topology/core_cpus_list") >> siblings))
            std::ifstream(path + "/topology/thread_siblings_list") >> siblings;
        if (siblings.empty() || !seen.insert(siblings).second)
            continue;

        unsigned rank = 0;
        if (!performanceList.empty())
            rank = contains(performanceList, cpu);
        else
            std::ifstream(path + "/cpu_capacity") >> rank;

        if (rank > best)
        {
            best = rank;
            result.clear();
        }
        if (rank == best)
            result.push_back(cpu);
    }
    return result;
}

inline bool apply(Target cpu)
{
    cpu_set_t target;
    CPU_ZERO(&target);
    CPU_SET(cpu, &target);
    return sched_setaffinity(0, sizeof(target), &target) == 0;
}

#elif defined(_WIN32)
using Target = GROUP_AFFINITY;

inline std::vector<Target> targets()
{
    DWORD size = 0;
    GetLogicalProcessorInformationEx(RelationProcessorCore, nullptr, &size);
    std::vector<BYTE> buffer(size);
    if (!size || !GetLogicalProcessorInformationEx(RelationProcessorCore,
            reinterpret_cast<PSYSTEM_LOGICAL_PROCESSOR_INFORMATION_EX>(buffer.data()), &size))
        return {};

    GROUP_AFFINITY group{};
    DWORD_PTR process = 0, system = 0;
    const bool restricted = GetThreadGroupAffinity(GetCurrentThread(), &group) &&
        GetProcessAffinityMask(GetCurrentProcess(), &process, &system) && process;
    std::vector<Target> result;
    BYTE best = 0;
    for (DWORD offset = 0; offset < size; )
    {
        const auto* entry = reinterpret_cast<const SYSTEM_LOGICAL_PROCESSOR_INFORMATION_EX*>(
            buffer.data() + offset);
        offset += entry->Size;
        const auto& core = entry->Processor;
        auto target = core.GroupMask[0];
        if (restricted && target.Group == group.Group)
            target.Mask &= process;
        if (!target.Mask || core.EfficiencyClass < best)
            continue;
        if (core.EfficiencyClass > best)
        {
            best = core.EfficiencyClass;
            result.clear();
        }
        // Keep one logical processor per physical core.
        target.Mask &= (~target.Mask + 1);
        result.push_back(target);
    }
    return result;
}

inline bool apply(const Target& target)
{
    return SetThreadGroupAffinity(GetCurrentThread(), &target, nullptr) != 0;
}

#else
struct Target {};
inline std::vector<Target> targets() { return {}; }
inline bool apply(Target) { return false; }
#endif
}
