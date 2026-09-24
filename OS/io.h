#pragma once
#include <errno.h>
#include <string.h>
#include <unistd.h>
#include <string>

using namespace std;

bool sendAll(int fd, const string &s) {
    size_t pos = 0;
    while (pos < s.size()) {
        ssize_t n = write(fd, s.data() + pos, s.size() - pos);
        if (n < 0 && errno == EINTR) continue;
        if (n <= 0) return false;
        pos += n;
    }
    return true;
}

int error(const string &name) {
    sendAll(2, name + ": " + strerror(errno) + "\n");
    return 1;
}

int readLine(string &line) {
    static char buf[4096];
    static ssize_t pos, end;
    line.clear();
    while (true) {
        if (pos == end) {
            do {
                end = read(0, buf, sizeof(buf));
            } while (end < 0 && errno == EINTR);
            if (end < 0) return -1;
            pos = 0;
            if (!end) return !line.empty();
        }
        char c = buf[pos++];
        if (c == '\n') {
            if (!line.empty() && line.back() == '\r') line.pop_back();
            return 1;
        }
        line += c;
    }
}
