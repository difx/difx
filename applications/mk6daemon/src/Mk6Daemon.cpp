#include <cstring>
#include <iostream>
#include <sstream>
#include <sys/stat.h>
#include <unistd.h>

#include <proc.h>
#include <difxmessage.h>
#include "Mk6Daemon.h"
#include "hostinfo.h"
#include <ctime>

using namespace std;

const unsigned int Mk6Daemon::LOAD_MON_INTERVAL = 30;
const unsigned int Mk6Daemon::MK6_MON_INTERVAL = 5;

/**
 * Constructor
 **/
//Mk6Daemon::Mk6Daemon(void)
Mk6Daemon::Mk6Daemon(string messageGroup, int messagePort, Logger *logger, bool logToConsole ) : logger_m(logger)
{
    //char hostName[32];
    //char domainName[100];
    maxUserIdLength_m = 32;

    dieNow = false;
    //size_t pos; 
    //isHeadNode = 0;
   //isEmbedded = 0;
    //noSu = 0;
    userID = "difx";
    messageGroup_m = messageGroup;
    messagePort = messagePort;

    // determine host info
    hostinfo_m = getAllHostInfo();
    hostname_m = hostinfo_m.hostname;

    // determine local & fqdn hostname
    /*gethostname(hostName, 32);
    getdomainname(domainName, 100);
    string host = (string)hostName;
    string domain = (string)domainName;

    if ((pos = host.find('.')) != string::npos) {
	    hostname_m = host.substr(0, pos);
	    hostnameFQDN_m = host;
    } else {
	    hostname_m = host;
	    hostnameFQDN_m = host + "." + domain;
    }
    */
    mark6_m = new Mark6();

    //initialize multicast 
    difxMessageInitFull(-1, "mk6daemon", hostname_m.c_str());
    difxMessageGetMulticastGroupPort( const_cast<char*>(messageGroup.c_str()), &messagePort);
    startMCListen();

    logFile_m = makeLogfileName();

    //validate();

    logger_m->log(INFO, "mk6daemon starting");
    difxMessageSendDifxInfo("mk6daemon starting");

    difxMessagePrint();

    
    // mark6meta library writes messages to clog
    // redirect clog to be able to write the messages to the mk6daemon log
    // the original destination of clog is stored and can be restored upon exit
    //psbuf = m_mk6out.rdbuf();
    //m_clogBackup = clog.rdbuf();
    //std::clog.rdbuf(psbuf);
}

Mk6Daemon::~Mk6Daemon()
{
    //delete logger_m;

    // revert clog redirection
    //clog.rdbuf(m_clogBackup);
}

/**
 * Performs sanity checks on the user supplied options
 **/
void Mk6Daemon::validate()
{
        //struct stat sb;

	/*
	// validate logPath exist
        if (stat(logPath_m.c_str(), &sb) != 0) {
            throw runtime_error(("log path does not exist: " + logPath_m));
        }

	// validate logPath is directory
        if (!S_ISDIR(sb.st_mode)) {
            throw runtime_error(("log path is not a directory: " + logPath_m));
        }
        
        //validate logPath is writable
        if (access(logPath_m.c_str(), W_OK) != 0) {
            throw runtime_error(("log path is not writable: " + logPath_m));
        }
	//
        //validate logFile is writable
        if (access(logFile_m.c_str(), W_OK) != 0) {
            throw runtime_error(("log file is not writable: " + logFile_m));
        }
 */ 
	// check length of userID
	if(userID.length() > maxUserIdLength_m)
	{
		fprintf(stderr, "Error: userID is longer than %d chars.\n", maxUserIdLength_m);
	}
}

/**
* Opens a listening socket for receiving multicast difx messages 
*
* @exception runtime_error in case the socket connection cannot be opened
**/

void Mk6Daemon::startMCListen()
{
        this->stopMCListen();

	//cout << "--------------G/S " << difxMessageGroup << " " << difxMessagePort << endl;
        mcSock_m = difxMessageReceiveOpen();

        if(mcSock_m < 0)
            throw runtime_error("Cannot open multicast socket connection");
}

/**
* Closes the multicast listening socket
**/
void Mk6Daemon::stopMCListen()
{
        difxMessageReceiveClose(mcSock_m);
        mcSock_m = 0;
}

/**
*
**/
string Mk6Daemon::makeLogfileName()
{

    char filename[256];
    time_t t =  time(0);
    float mjd = 40587.0 + t/86400.0;

    snprintf(filename, 256, "%s/%s.%5.0f.log", logPath_m.c_str(), hostname_m.c_str(), mjd);

    return ((string)filename);
}

void Mk6Daemon::cmdModinit(string command)
{
	int slot = -1;
	//char vsn[8];

	//cout << command << " " << command.c_str() << endl;
	//command = "modinit_a_SAO%0003";
	//scanf(command.c_str(), "modinit_%d_%8s", &slot, vsn);
	//string vsnStr = vsn;

	string vsn = command.substr(10);
	try {
		slot = stoi(command.substr(8, 1));
	}
	catch (std::invalid_argument const& ex) {

		logger_m->log(ERROR, "Slot number provided in modinit command must be an integer. Skipping modinit.");
		return;
	}

	if ((slot <= 0) || (slot > mark6_m->getNumSlots())) {
		logger_m->log(WARNING, "Invalid slot number provided in modinit command: " + to_string(slot));
		return;
	} 

	if (vsn.size() != 8) {
		logger_m->log(WARNING, "Invalid VSN provided in modinit command: " + vsn);
		cout <<vsn.size() << endl;
                return;
        }

	if(slot >= 1) {
		logger_m->log(INFO, "Will execute command= " + command + " on slot " + to_string(slot));

		// mark6meta starts slot indexing at 0
		mark6_m->modInit(slot-1, string(vsn));
	}
}
void Mk6Daemon::handleCommand(string command)
{
	//cmd = G->body.command.command;
	cout << "Command " << command << endl;

 	if(command.rfind("modinit_", 0) == 0)
        {
		cmdModinit(command);
	}

	//snprintf_warn(message, DIFX_MESSAGE_LENGTH, "Command: from=%s identifier=%s command=%s\n", G->from, G->identifier, cmd);
	//Logger_logData(D->log, command);
}

void Mk6Daemon::checkLoad()
{
        long long curRX, curTX;
        float l1, l5, l15;
        int memused, memtot;
        char message[DIFX_MESSAGE_LENGTH];
        unsigned int netTXRate;
        unsigned int netRXRate;
        int v;

        // load
        v = procGetCPU(&l1, &l5, &l15);
        if (v < 0)
            logger_m->log(WARNING, "Cannot obtain current system load");
        
        // memory usage
        v = procGetMem(&memused, &memtot);
        if(v < 0)
            logger_m->log(WARNING, "Cannot obtain current memory usage");

        // network load 
        v = procGetNet(&curRX, &curTX);
        if(v < 0)
            logger_m->log(WARNING, "Cannot obtain current network stats");


        //calculate network load based on new and previous number of rx/tx bytes
        if(lastRX_m > 0 || lastTX_m > 0)
        {
                long long d;

                d = curRX - lastRX_m;
                netRXRate = d / LOAD_MON_INTERVAL;

                d = curTX - lastTX_m;
                netTXRate = d / LOAD_MON_INTERVAL;
        }
        else
        {
                netRXRate = 0;
                netTXRate = 0;
        }

        lastRX_m = curRX;
        lastTX_m = curTX;

        snprintf(message, DIFX_MESSAGE_LENGTH,
                "LOAD: %4.2f %d %d %5.3f %5.3f \n", l1, memused ,memtot , netRXRate*8.0e-6, netTXRate*8.0e-6);

        logger_m->log(INFO, (string)message);
}

/**
* Determines the currently mounted modules and broadcasts their VSNs
**/
void Mk6Daemon::checkMk6Status()
{
    try
    {
          mark6_m->pollDevices();

          //mark6->sendStatusMessage();

          mark6_m->sendSlotStatusMessage();

          std::vector<Mark6Module> modules = mark6_m->getModules();

          std::stringstream stream;
          stream.str("");
          //if (mark6_m->isModuleChange()) {
              for (unsigned int i=0; i< modules.size(); i++) {
            
                  //if (modules[i].getVSN() == "")
                  //    continue;

                  stream << "slot " << i+1 << ": " <<  modules[i].getVSN() << " ";
              }
              logger_m->log( INFO, stream.str());
          //}
    }
    catch(Mark6InvalidMetadata& ex) {
        cerr << "No valid Mark6 metadata found, retrying again later. The error was: " << ex.what() << endl;
    }
}

/**
  @brief Checks whether the received difx message is intended for this host

  @param[in] message Pointer to the DiFXMessage
  @return 1 in case the message is addresses to this host
  @return 0 otherwise
  */
int Mk6Daemon::messageForMe(const DifxMessageGeneric *message)
{
        if(message->nTo < 1) {
                return 0;
        }

	// all valid to fields for this host
	vector<string> validTo {"all", "mark6", "swc"};
	validTo.insert(validTo.end(), hostinfo_m.hostnames.begin(), hostinfo_m.hostnames.end());
	validTo.insert(validTo.end(), hostinfo_m.hostnames.begin(), hostinfo_m.hostnames.end());
	validTo.insert(validTo.end(), hostinfo_m.ipv4Addresses.begin(), hostinfo_m.ipv4Addresses.end());
	validTo.insert(validTo.end(), hostinfo_m.ipv6Addresses.begin(), hostinfo_m.ipv6Addresses.end());

        for(int t = 0; t < message->nTo; ++t) {
		// check if to in valid range
		for(unsigned long i=0; i < validTo.size(); i++){
   			if (validTo[i] == (string)message->to[t])
				return 1;
		}
        }

        return 0;
}

void Mk6Daemon::receiveDifxMessage()
{
    char message[DIFX_MESSAGE_LENGTH];
    int n;
    int numErr;
    DifxMessageGeneric G;
    char from[64];
    std::time_t t;
    std::tm* now;
    int count = 0;

    for(;;)
    { 
        t = std::time(0) ;
        now = std::localtime(&t);

        asctime(now);
        n = difxMessageReceive(mcSock_m, message, DIFX_MESSAGE_LENGTH-1, from);

	// no more messages in the queue
        if (n <= 0)
           break;

        count++;
        message[n] = 0;

        numErr = difxMessageParse(&G, message);

	if (numErr == 0 && G.type == DIFX_MESSAGE_COMMAND)
	{
		if (messageForMe (&G)) {
			cout << "For me: " << G.body.command.command << endl;
			handleCommand(G.body.command.command);
		} 
		else {
		cout << "Found command" << endl;
		//cout << n << " " << v << endl;
		difxMessageGenericPrint(&G);
		}
	}
    }
    cout <<  "done parsing " << count << " messages " << asctime(now) << endl;

}
