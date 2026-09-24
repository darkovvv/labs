#include "common.h"

int main() {
    string line;
    int state;
    while ((state = readLine(line)) > 0) {
        bool ok = capital(line);
        if (ok && !sendAll(1, line + "\n")) return error("file");
        if (!sendAll(3, ok ? "+" : "-")) return error("reply");
    }
    if (state < 0) return error("pipe");
    if (close(1)) return error("file");
    return 0;
}
