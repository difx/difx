#pragma once

#include <string>
#include <vector>

struct HostInfo {
    std::vector<std::string> hostnames;
    std::vector<std::string> ipv4Addresses;
    std::vector<std::string> ipv6Addresses;
    std::string hostname;
};

HostInfo getAllHostInfo();
void printHostInfo(const HostInfo& info);
