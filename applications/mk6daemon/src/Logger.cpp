#include <ctime> 
#include <fstream> 
#include <iostream> 
#include <sstream> 

#include <Logger.h> 

using namespace std; 


/**
Constructor: Opens the log file in append mode 
*/
Logger::Logger(const string& filename, LogLevel logLevel, bool toConsole = false)
{ 
    
    logFile_m.open(filename, ios::app); 
    if (!logFile_m.is_open()) { 
        cerr << "Error opening log file: " << filename << endl; 
    } 

    toConsole_m = toConsole;
    logLevel_m = logLevel;
} 

/**
Destructor: Closes the log file 
*/
Logger::~Logger()
{ 
    logFile_m.close(); 
} 

/**
Logs a message with a given log level 
*/ 
void Logger::log(LogLevel level, const string message) 
{ 

    if (level > logLevel_m)
	    return;

    // Get current timestamp 
    time_t now = time(0); 
    tm* timeinfo = localtime(&now); 
    char timestamp[20]; 
    strftime(timestamp, sizeof(timestamp), 
        "%Y-%m-%d %H:%M:%S", timeinfo); 

    // Create log entry 
    ostringstream logEntry; 
    logEntry << "[" << timestamp << "] "
        << levelToString(level) << ": " << message 
        << endl; 

    // Output to console 
    if (toConsole_m)
        cout << logEntry.str(); 

    // Output to log file 
    if (logFile_m.is_open()) { 
      logFile_m << logEntry.str(); 
      logFile_m.flush(); // Ensure immediate write to file 
    } 
} 

/**
  Converts log level to a string
  */
string Logger::levelToString(LogLevel level) 
{ 
    switch (level) { 
    case VERBOSE: 
      return "VERBOSE"; 
    case INFO: 
      return "INFO"; 
    case WARNING: 
      return "WARNING"; 
    case ERROR: 
      return "ERROR"; 
    case NONE: 
      return "NONE"; 
    default: 
      return "UNKNOWN"; 
    } 
} 


