#include <getopt.h>
#include <iostream>
#include <stdlib.h>
#include <signal.h>
#include <iostream>
#include <sstream>
#include <fstream>
#include <mark6meta/Mark6.h>
#include <mark6meta/Mark6Meta.h>
#include <Mk6Daemon.h>
#include <semaphore.h> 
#include <fcntl.h>  
#include "../config.h"
#include "Logger.h"

#include <sys/file.h>

using namespace std;

const char program[] = PACKAGE_NAME;
const char author[]  = PACKAGE_BUGREPORT;
const char version[] = VERSION;

// defaults (can be overriden by the environment or command line options
string logPath = "/tmp";
string userID = "difx";
string messageGroup = "224.2.2.1";
unsigned int messagePort = 50200;

Logger *logger = NULL;
string logfile = "";

//--------
std::streambuf* backup;
int num = -1;
bool is_beep = false;
float sigma = 2.034;
std::string write_file = "default_file.txt";

struct {
    string  logPath ="/tmp";
    bool  console = false;
    LogLevel logLevel = INFO;
} options;

/**
*
**/
void cleanExit (int exitCode)
{
    
    if (exitCode > 0) {
	    cerr << "Aborting" << endl;
	    if (logger != NULL)
		logger->log(ERROR, "Aborting. Check log file: " + logfile);
    }
    else
	    cout << "Exiting" << endl;


    // remove named semaphore
    sem_unlink ("/mk6daemon");

    exit(exitCode);
}

void printUsage()
{
    std::cout <<
            "--logpath/-p <path>:     Specify the path under which the logfile will be created [default: /tmp].\n"
            "--console/-c:        Print log output also to console.[default: false|\n"
            "--level/-l:        Log level; one of: 0=None,1=Error,2=Warning,3=Info,4=verbose. [default: 3].\n"
            "--help:              Show help\n";
    cleanExit(0);
}

/**
 * Parse the command line options
 **/
void parseArgs(int argc, char** argv)
{
    const char* const short_opts = "p:cl:h";
    const option long_opts[] = {
            {"logpath", required_argument, nullptr, 'p'},
            {"console", no_argument, nullptr, 'c'},
            {"level", required_argument, nullptr, 'l'},
     //       {"beep", no_argument, nullptr, 'b'},
    //        {"sigma", required_argument, nullptr, 's'},
     //       {"writeFile", required_argument, nullptr, 'w'},
      ////      {"help", no_argument, nullptr, 'h'},
            {nullptr, no_argument, nullptr, 0}
    };

    while (true)
    {
        const auto opt = getopt_long(argc, argv, short_opts, long_opts, nullptr);

        if (-1 == opt)
            break;

        switch (opt)
        {
        case 'p':
            options.logPath = (string) optarg;
            break;

        case 'c':
            options.console = true;
            break;

        case 'l':
		switch (atoi(optarg)) {
			case 0:
				options.logLevel = LogLevel::NONE;
				break;
			case 1:
				options.logLevel = LogLevel::ERROR;
				break;
			case 2:
				options.logLevel = LogLevel::WARNING;
				break;
			case 3:
                                options.logLevel = LogLevel::INFO;
                                break;
			case 4:
                                options.logLevel = LogLevel::VERBOSE;
                                break;
		}

            break;

	    /*
        case 'b':
            is_beep = true;
            std::cout << "Beep is set to true\n";
            break;

        case 's':
            sigma = std::stof(optarg);
            std::cout << "Sigma set to: " << sigma << std::endl;
            break;

        case 'w':
            write_file = std::string(optarg);
            std::cout << "Write file set to: " << write_file << std::endl;
            break;
	    */

        case 'h': // -h or --help
        case '?': // Unrecognized option
        default:
            printUsage();
            break;
        }
    }
}

/**
** Overrides default settings from environment variables
**/

void initFromEnv()
{
   const char *e;

    // determine log path from environment
    e = getenv("DIFX_LOG_PATH");
    if(e)
        options.logPath = (string)e;

    // determine default DIFX user id
    e = getenv("DIFX_USER_ID");
    if(e)
        userID = {e};

    // determine multicast group and port from the environent
    e = getenv("DIFX_MESSAGE_PORT");
    if (e) {
        stringstream strValue;
        strValue << e;
        strValue >> messagePort;
    }
    e = getenv("DIFX_MESSAGE_GROUP");
    if (e)
        messageGroup = e;

    // In case a dedicated multicast group is defined for Mark6
    // message then override messageGroup and messagePort
    e = getenv("MARK6_MESSAGE_PORT");
    if (e) {
	stringstream strValue;
	strValue << e;
	strValue >> messagePort;
					    }
    e = getenv("MARK6_MESSAGE_GROUP");
    if (e)
	messageGroup = e;

    cout << messageGroup << " " << messagePort << endl;

}


/**
* Sinal handler to be called on SIGINT and SIGTERM events
**/
void intHandler (int s){
    cout << "Terminating program" << endl;
    cleanExit(-1);
}


string makeLogfileName(string logPath)
{

    char hostName[32];
    char filename[256];
    time_t t =  time(0);
    float mjd = 40587.0 + t/86400.0;
    gethostname(hostName, 32);
    string host = (string)hostName;

    snprintf(filename, 256, "%s/%s.%5.0f.mylog", logPath.c_str(), hostName, mjd);

    return ((string)filename);
}

void handle_mark6meta_log(mark6meta::LogLevel level, std::string_view msg) 
{
	LogLevel logLevel;

	switch (level) {
		case mark6meta::LogLevel::Verbose:
			logLevel = LogLevel::VERBOSE;
			break;
		case mark6meta::LogLevel::Info:
			logLevel = LogLevel::INFO;
			break;
		case mark6meta::LogLevel::Warning:
			logLevel = LogLevel::WARNING;
			break;
		case mark6meta::LogLevel::Error:
			logLevel = LogLevel::ERROR;
			break;
	}
	logger->log(logLevel, (string) msg);
}


int main(int argc, char **argv)
{
    std:: ostringstream mk6out;
    time_t now, lastTime, lastLoadCheck, lastVSNCheck;
    double mjd;
    Mk6Daemon *mk6d;
    sem_t *sem; 
    fd_set socks;
    int highSock;
    int readSocks;
    struct timeval timeout;


    // install signal handlers for user/software termination
    signal (SIGINT, intHandler);
    signal (SIGTERM, intHandler);


    try {
        // create named semaphore 
        sem = sem_open ("/mk6daemon", O_CREAT | O_EXCL, 0644, 1); 
 //     sem = sem_open ("/mk6daemon", O_CREAT , 0644, value); 

        // validate that no other instance of mk6daemon is running
        if (sem == SEM_FAILED) {
            cerr << "mk6daemon is already running. Terminate it and retry." << endl;
            cerr << "In case no other instance of mark6daemon is running remove /dev/shm/sem.mk6daemon and retry." << endl;
            cleanExit(-1);
        }

        // initialize defaults from the environment
        initFromEnv();

        // parse command line arguments
        parseArgs(argc, argv);

    	//construct logger
	logfile = makeLogfileName(options.logPath);
    	logger = new Logger(logfile, options.logLevel, options.console);

	// register mark6meta callback function for getting mark6meta library logging info
	mark6meta::Logger::set_callback(handle_mark6meta_log, mark6meta::LogLevel::Verbose);

        mk6d = new Mk6Daemon(messageGroup, messagePort, logger, options.console);

        cout << "Using log path: " << mk6d->logPath() << endl;
        
        // mark6meta library writes messages to clog
        // redirect clog to be able to write the messages to the mk6daemon log
        //backup = clog.rdbuf();
        //clog.rdbuf(mk6out.rdbuf());
        //Logger_logData(mk6daemon.log, mk6out.str().c_str());
        //mk6out.str("");

        //attach Mark6
        //mk6d->mark6 = new Mark6();


        lastTime = lastLoadCheck = lastVSNCheck = time(0);

        // main loop
        while(!mk6d->dieNow)
        {
            now = time(0);

            // continue until next 1 second boundary
            if(now == lastTime) 
                continue;
            lastTime = now;

            // monitors system/memory/network load
            //if( (t % Mk6Daemon::LOAD_MON_INTERVAL) == 0) {
            if( difftime(now, lastLoadCheck) >= Mk6Daemon::LOAD_MON_INTERVAL) {
                    mk6d->checkLoad();
		    lastLoadCheck = now;
            }

            // check every 5 seconds
	    //cout << now << " " << Mk6Daemon::MK6_MON_INTERVAL << " " << now % Mk6Daemon::MK6_MON_INTERVAL << endl;
            if( difftime(now, lastVSNCheck) >= Mk6Daemon::MK6_MON_INTERVAL) {
                mk6d->checkMk6Status();
		lastVSNCheck = now;
            }

	    // checking for commands on sockets
            highSock = 0;
            FD_ZERO(&socks);
            if(mk6d->mcSock())
                {
                        FD_SET(mk6d->mcSock(), &socks);
                        if(mk6d->mcSock() > highSock)
                        {
                                highSock = mk6d->mcSock();
                        }
                }

            readSocks = select(highSock+1, &socks, 0, 0, &timeout);
            if(mk6d->mcSock() && FD_ISSET(mk6d->mcSock(), &socks))
            {
                  cout << "reading" << endl;
                  mk6d->receiveDifxMessage();
            }
        }
    }
    catch (const std::exception& e) {
        cerr << "Error: " << e.what() << endl;
	if (logger != NULL)
		logger->log(ERROR, (string) e.what());
	cleanExit(1);
    }

    cleanExit(0); 
}
