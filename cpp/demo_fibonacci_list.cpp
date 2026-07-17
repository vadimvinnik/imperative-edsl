#include "imperative_edsl.h"

#include <iostream>
#include <vector>

using namespace ImperativeEdsl;

std::vector<int> fibonacciList(int n) {
    auto fibListAction =
        load<std::string, int, unit, int>(0) >>
        poke<std::string, int>("x") >>
        load<std::string, int, unit, int>(1) >>
        poke<std::string, int>("y") >>
        load<std::string, int, unit, int>(n) >>
        poke<std::string, int>("n") >>
        load<std::string, int, unit, std::vector<int>>(std::vector<int>{}) >>
        while_do<std::string, int, std::vector<int>>(
            peek<std::string, int, std::vector<int>>("n") >> dip1<std::string, int, int, bool>([](int x) { return x != 0; }),
            merge2<std::string, int, std::vector<int>, int, std::vector<int>, std::vector<int>>(
                [](int x, const std::vector<int>& xs) {
                    std::vector<int> result = xs;
                    result.push_back(x);
                    return result;
                },

                merge2<std::string, int, std::vector<int>, int, int, int>(
                    [](int a, int b) { return a + b; },
                    peek<std::string, int, std::vector<int>>("x"),
                    peek<std::string, int, std::vector<int>>("y")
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
                poke<std::string, int>("n") >>
                peek<std::string, int, unit>("x"),

                nop<std::string, int, std::vector<int>>()
            )
        );

    auto result = call(fibListAction)(initial<std::string, int>());
    return result.value;
}

int main() {
    int n = 10;
    auto fibs = fibonacciList(n);

    std::cout << "First " << n << " Fibonacci numbers:" << std::endl;
    for (size_t i = 0; i < fibs.size(); ++i) {
        std::cout << "fib(" << i << ") = " << fibs[i] << std::endl;
    }
    return 0;
}
