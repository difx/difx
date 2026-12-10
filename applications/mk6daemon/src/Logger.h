/***************************************************************************
 *   This program is free software; you can redistribute it and/or modify  *
 *   it under the terms of the GNU General Public License as published by  *
 *   the Free Software Foundation; either version 3 of the License, or     *
 *   (at your option) any later version.                                   *
 *                                                                         *
 *   This program is distributed in the hope that it will be useful,       *
 *   but WITHOUT ANY WARRANTY; without even the implied warranty of        *
 *   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the         *
 *   GNU General Public License for more details.                          *
 *                                                                         *
 *   You should have received a copy of the GNU General Public License     *
 *   along with this program; if not, write to the                         *
 *   Free Software Foundation, Inc.,                                       *
 *   59 Temple Place - Suite 330, Boston, MA  02111-1307, USA.             *
 ***************************************************************************/


#ifndef __LOGGER_H__
#define __LOGGER_H__


#include <fstream>
#include <iostream>
#include <sstream>

// Enum to represent log levels
//enum LogLevel { DEBUG, INFO, WARNING, ERROR, CRITICAL };
enum LogLevel { NONE, ERROR, INFO, WARNING, VERBOSE };

class Logger
{
public:
    Logger(const std::string& logfile, LogLevel logLevel, bool toConsole);
    ~Logger();
    void log(LogLevel level, const std::string message);
    const LogLevel& getLogLevel() const { return logLevel_m; }
    void setLogLevel(const LogLevel& logLevel) { logLevel_m = logLevel; }

private:
    std::ofstream logFile_m; 
    bool toConsole_m;
    LogLevel logLevel_m;
    std::string levelToString(LogLevel level);
};

#endif
