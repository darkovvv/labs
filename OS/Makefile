CXXFLAGS = -std=c++17 -O2 -Wall -Wextra -pedantic
all: parent child

parent child: %: %.cpp common.h io.h
	$(CXX) $(CXXFLAGS) $< -o $@

clean:
	rm -f parent child
