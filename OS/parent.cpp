#include "common.h"
#include <signal.h>

int main(int argc, char *argv[]) {
    int input = -1;
    if (argc > 1) {
        input = open(argv[1], O_RDONLY);
        if (input < 0) {
            sendAll(2, string("Input file not found: ") + argv[1] + "\n");
            return error("input");
        }
    } else if (isatty(0)) {
        sendAll(1, "Enter output file name, then words (empty line or Ctrl+D to finish)\n");
    }
    int file = openOutput();
    if (file < 0) return error("output");
    int data[2], reply[2];
    if (pipe(data) || pipe(reply)) return error("pipe");
    if (signal(SIGPIPE, SIG_IGN) == SIG_ERR) return error("signal");

    pid_t pid = fork();
    if (pid < 0) return error("fork");
    if (!pid) {
        close(data[1]);
        close(reply[0]);
        if (dup2(data[0], 0) < 0 || dup2(file, 1) < 0) return error("dup2");
        close(file);
        if (dup2(reply[1], 3) < 0) return error("dup2");
        close(data[0]);
        close(reply[1]);
        execl("./child", "child", (char *)nullptr);
        return error("exec");
    }

    close(file);
    close(data[0]);
    close(reply[1]);
    if (input >= 0) {
        if (dup2(input, 0) < 0) return error("dup2");
        close(input);
    }
    string line;
    int state;
    while ((state = readLine(line)) > 0) {
        if (line.empty()) {
            if (input >= 0) continue;
            state = 0;
            break;
        }
        line += '\n';
        if (!sendAll(data[1], line)) {
            error("pipe");
            break;
        }
        char result;
        ssize_t n;
        do {
            n = read(reply[0], &result, 1);
        } while (n < 0 && errno == EINTR);
        if (n < 0) error("reply");
        if (n != 1) break;
        if (result == '-' && !sendAll(1, "Expected uppercase\n")) {
            error("stdout");
            break;
        }
    }
    if (state < 0) error("stdin");
    close(data[1]);
    close(reply[0]);
    return finish(pid) || state != 0;
}
