#include "hostinfo.h"
#include <iostream>
#include <string>
#include <vector>
#include <algorithm>
#include <cstring>

#include <unistd.h>
#include <sys/types.h>
#include <sys/socket.h>
#include <netdb.h>
#include <arpa/inet.h>
#include <ifaddrs.h>
#include <net/if.h>

// Returns true if the given name or IP refers to localhost and should be excluded
bool isLocalhost(const std::string& value) {
    static const std::vector<std::string> localhostEntries = {
        "localhost",
        "localhost.localdomain",
        "localhost4",
        "localhost4.localdomain4",
        "localhost6",
        "localhost6.localdomain6",
        "127.0.0.1",
        "::1"
    };
    return std::find(localhostEntries.begin(), localhostEntries.end(), value)
           != localhostEntries.end();
}

// Returns true if the IP address is a loopback address
bool isLoopbackIP(const struct sockaddr* addr) {
    if (addr->sa_family == AF_INET) {
        const struct sockaddr_in* ipv4 = reinterpret_cast<const struct sockaddr_in*>(addr);
        // 127.0.0.0/8 range
        return (ntohl(ipv4->sin_addr.s_addr) >> 24) == 127;
    } else if (addr->sa_family == AF_INET6) {
        const struct sockaddr_in6* ipv6 = reinterpret_cast<const struct sockaddr_in6*>(addr);
        return IN6_IS_ADDR_LOOPBACK(&ipv6->sin6_addr);
    }
    return false;
}

// Extract the short hostname (strip everything from the first '.' onward)
std::string extractShortHostname(const std::string& hostname) {
    const size_t dotPos = hostname.find('.');
    if (dotPos == std::string::npos) {
        return hostname;
    }
    return hostname.substr(0, dotPos);
}

// Convert a sockaddr to an IP address string
std::string ipToString(const struct sockaddr* addr) {
    char ipStr[INET6_ADDRSTRLEN];

    if (addr->sa_family == AF_INET) {
        const struct sockaddr_in* ipv4 = reinterpret_cast<const struct sockaddr_in*>(addr);
        inet_ntop(AF_INET, &(ipv4->sin_addr), ipStr, INET_ADDRSTRLEN);
    } else if (addr->sa_family == AF_INET6) {
        const struct sockaddr_in6* ipv6 = reinterpret_cast<const struct sockaddr_in6*>(addr);
        inet_ntop(AF_INET6, &(ipv6->sin6_addr), ipStr, INET6_ADDRSTRLEN);
    } else {
        return "";
    }

    return std::string(ipStr);
}

// Add a value to a vector only if not already present and not a localhost entry
void addUniqueHostname(std::vector<std::string>& vec, const std::string& value) {
    if (!value.empty()
        && !isLocalhost(value)
        && std::find(vec.begin(), vec.end(), value) == vec.end()) {
        vec.push_back(value);
    }
}

void addUniqueIP(std::vector<std::string>& vec, const std::string& value) {
    if (!value.empty()
        && !isLocalhost(value)
        && std::find(vec.begin(), vec.end(), value) == vec.end()) {
        vec.push_back(value);
    }
}

// Resolve a hostname to collect associated IPs and canonical name
void resolveHostname(const std::string& hostname, HostInfo& info) {
    struct addrinfo hints{};
    struct addrinfo* result = nullptr;

    hints.ai_family   = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    hints.ai_flags    = AI_CANONNAME;

    if (getaddrinfo(hostname.c_str(), nullptr, &hints, &result) != 0) {
        return;
    }

    for (struct addrinfo* rp = result; rp != nullptr; rp = rp->ai_next) {
        // Skip loopback addresses entirely
        if (isLoopbackIP(rp->ai_addr)) continue;

        // Add canonical name if available
        if (rp->ai_canonname) {
            addUniqueHostname(info.hostnames, std::string(rp->ai_canonname));
        }

        // Add IP address to appropriate list
        std::string ip = ipToString(rp->ai_addr);
        if (!ip.empty()) {
            if (rp->ai_family == AF_INET) {
                addUniqueIP(info.ipv4Addresses, ip);
            } else if (rp->ai_family == AF_INET6) {
                addUniqueIP(info.ipv6Addresses, ip);
            }
        }

        // Reverse lookup to discover additional hostnames
        char host[NI_MAXHOST];
        if (getnameinfo(rp->ai_addr,
                        static_cast<socklen_t>(rp->ai_addrlen),
                        host, NI_MAXHOST,
                        nullptr, 0, 0) == 0) {
            addUniqueHostname(info.hostnames, std::string(host));
        }
    }

    freeaddrinfo(result);
}

// Enumerate all network interface addresses
void getInterfaceAddresses(HostInfo& info) {
    struct ifaddrs* ifaddr = nullptr;

    if (getifaddrs(&ifaddr) == -1) {
        std::cerr << "getifaddrs failed: " << strerror(errno) << "\n";
        return;
    }

    for (struct ifaddrs* ifa = ifaddr; ifa != nullptr; ifa = ifa->ifa_next) {
        if (!ifa->ifa_addr) continue;

        // Skip interfaces that are down
        if (!(ifa->ifa_flags & IFF_UP)) continue;

        // Skip loopback interfaces
        if (ifa->ifa_flags & IFF_LOOPBACK) continue;

        const int family = ifa->ifa_addr->sa_family;
        if (family != AF_INET && family != AF_INET6) continue;

        // Skip loopback addresses even on non-loopback interfaces
        if (isLoopbackIP(ifa->ifa_addr)) continue;

        std::string ip = ipToString(ifa->ifa_addr);
        if (ip.empty()) continue;

        // Add to appropriate IP list
        if (family == AF_INET) {
            addUniqueIP(info.ipv4Addresses, ip);
        } else {
            addUniqueIP(info.ipv6Addresses, ip);
        }

        // Reverse DNS lookup to discover hostnames from this interface address
        char host[NI_MAXHOST];
        socklen_t addrLen = (family == AF_INET) ? sizeof(struct sockaddr_in)
                                                 : sizeof(struct sockaddr_in6);
        if (getnameinfo(ifa->ifa_addr, addrLen,
                        host, NI_MAXHOST,
                        nullptr, 0, 0) == 0) {
            addUniqueHostname(info.hostnames, std::string(host));
        }
    }

    freeifaddrs(ifaddr);
}

// Perform reverse DNS lookups on all collected IP addresses
void reverseResolveAllIPs(HostInfo& info) {
    for (const auto& ip : info.ipv4Addresses) {
        struct sockaddr_in sa{};
        sa.sin_family = AF_INET;
        inet_pton(AF_INET, ip.c_str(), &sa.sin_addr);

        char host[NI_MAXHOST];
        if (getnameinfo(reinterpret_cast<struct sockaddr*>(&sa),
                        sizeof(sa), host, NI_MAXHOST,
                        nullptr, 0, 0) == 0) {
            addUniqueHostname(info.hostnames, std::string(host));
        }
    }

    for (const auto& ip : info.ipv6Addresses) {
        struct sockaddr_in6 sa{};
        sa.sin6_family = AF_INET6;
        inet_pton(AF_INET6, ip.c_str(), &sa.sin6_addr);

        char host[NI_MAXHOST];
        if (getnameinfo(reinterpret_cast<struct sockaddr*>(&sa),
                        sizeof(sa), host, NI_MAXHOST,
                        nullptr, 0, 0) == 0) {
            addUniqueHostname(info.hostnames, std::string(host));
        }
    }
}

HostInfo getAllHostInfo() {
    HostInfo info;

    // Step 1: Get the short local hostname
    char shortHostname[256];
    if (gethostname(shortHostname, sizeof(shortHostname)) != 0) {
        std::cerr << "gethostname failed: " << strerror(errno) << "\n";
        return info;
    }

    info.hostname =( std::string) shortHostname;

    // Always add the plain short hostname first (no domain suffix)
    addUniqueHostname(info.hostnames, std::string(shortHostname));

    // Step 2: Resolve short hostname to get FQDN and associated IPs
    resolveHostname(shortHostname, info);

    // Step 3: Explicitly fetch and resolve the FQDN via AI_CANONNAME
    {
        struct addrinfo hints{};
        struct addrinfo* result = nullptr;
        hints.ai_family   = AF_UNSPEC;
        hints.ai_socktype = SOCK_STREAM;
        hints.ai_flags    = AI_CANONNAME;

        if (getaddrinfo(shortHostname, nullptr, &hints, &result) == 0) {
            if (result && result->ai_canonname) {
                std::string fqdn(result->ai_canonname);
                addUniqueHostname(info.hostnames, fqdn);

                // Also ensure the short form of the FQDN is included
                addUniqueHostname(info.hostnames, extractShortHostname(fqdn));

                // Resolve FQDN if it differs from the short hostname
                if (fqdn != std::string(shortHostname)) {
                    resolveHostname(fqdn, info);
                }
            }
            freeaddrinfo(result);
        }
    }

    // Step 4: Enumerate all network interface addresses
    getInterfaceAddresses(info);

    // Step 5: Reverse DNS lookup on all collected IPs for any remaining hostnames
    reverseResolveAllIPs(info);

    // Step 6: Ensure the plain short hostname is present (it may have been
    //         resolved to a FQDN and the short form lost along the way)
    addUniqueHostname(info.hostnames, std::string(shortHostname));

    // Step 7: For every discovered hostname, also add the short form
    //         (take a snapshot first to avoid modifying while iterating)
    const std::vector<std::string> snapshot = info.hostnames;
    for (const auto& name : snapshot) {
        addUniqueHostname(info.hostnames, extractShortHostname(name));
    }

    return info;
}

void printHostInfo(const HostInfo& info) {
    std::cout << "=== Local Host Identifications ===\n\n";

    std::cout << "--- Hostname (short)---\n";
    std::cout << info.hostname << std::endl;
    std::cout << "--- Hostnames ---\n";
    if (info.hostnames.empty()) {
        std::cout << "  (none found)\n";
    }
    for (const auto& hostname : info.hostnames) {
        std::cout << "  " << hostname << "\n";
    }

    std::cout << "\n--- IPv4 Addresses ---\n";
    if (info.ipv4Addresses.empty()) {
        std::cout << "  (none found)\n";
    }
    for (const auto& ip : info.ipv4Addresses) {
        std::cout << "  " << ip << "\n";
    }

    std::cout << "\n--- IPv6 Addresses ---\n";
    if (info.ipv6Addresses.empty()) {
        std::cout << "  (none found)\n";
    }
    for (const auto& ip : info.ipv6Addresses) {
        std::cout << "  " << ip << "\n";
    }

    std::cout << "\n=== Summary ===\n";
    std::cout << "Total hostnames : " << info.hostnames.size()     << "\n";
    std::cout << "Total IPv4 addrs: " << info.ipv4Addresses.size() << "\n";
    std::cout << "Total IPv6 addrs: " << info.ipv6Addresses.size() << "\n";
}

/*int main() {
    HostInfo info = getAllHostInfo();
    printHostInfo(info);
    return 0;
}*/
