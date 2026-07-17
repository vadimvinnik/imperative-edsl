#include "imperative_edsl.h"

#include <iostream>

using namespace ImperativeEdsl;

int fibonacci(int n) {
    Action<std::string, int, unit, int> fibAction =
        load<std::string, int, unit, int>(0) >>
        poke<std::string, int>("x") >>
        load<std::string, int, unit, int>(1) >>
        poke<std::string, int>("y") >>
        load<std::string, int, unit, int>(n) >>
        poke<std::string, int>("n") >>
        while_do<std::string, int, unit>(
            peek<std::string, int, unit>("n") >> dip1<std::string, int, int, bool>([](int x) { return x != 0; }),
            merge2<std::string, int, unit, int, int, int>(
                [](int a, int b) { return a + b; },
                peek<std::string, int, unit>("x"),
                peek<std::string, int, unit>("y")
            ) >>
            hiding<std::string, int, int, unit>(
                std::vector<std::string>{"t"},
                poke<std::string, int>("t") >>
                peek<std::string, int, unit>("y") >>
                poke<std::string, int>("x") >>
                peek<std::string, int, unit>("t") >>
                poke<std::string, int>("y")
            ) >>
            peek<std::string, int, unit>("n") >>
            dip1<std::string, int, int, int>([](int x) { return x - 1; }) >>
            poke<std::string, int>("n")
        ) >>
        peek<std::string, int, unit>("x");

    auto result = call(fibAction)(initial<std::string, int>());
    return result.value;
}

int main() {
    std::cout << "Fibonacci numbers:" << std::endl;
    for (int i = 0; i <= 10; ++i) {
        std::cout << "fib(" << i << ") = " << fibonacci(i) << std::endl;
    }
    return 0;
}
