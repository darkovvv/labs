#pragma once
#include "io.h"
#include <fcntl.h>
#include <sys/wait.h>

bool capital(const string &s) {
    if (s.empty()) return false;
    if (s[0] >= 'A' && s[0] <= 'Z') return true;
    if (s.size() < 2 || (unsigned char)s[0] != 0xD0) return false;
    unsigned char c = s[1];
    return c == 0x81 || (c >= 0x90 && c <= 0xAF);
}

int openOutput() {
    string path;
    int result = readLine(path);
    if (result < 0) return -1;
    if (path.empty() || path.find('\0') != string::npos) {
        errno = EINVAL;
        return -1;
    }
    return open(path.c_str(), O_WRONLY | O_CREAT | O_TRUNC, 0644);
}

int finish(pid_t pid) {
    int status;
    while (waitpid(pid, &status, 0) < 0) {
        if (errno != EINTR) return error("waitpid");
    }
    return !WIFEXITED(status) || WEXITSTATUS(status) != 0;
}
