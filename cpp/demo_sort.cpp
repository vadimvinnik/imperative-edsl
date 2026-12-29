#include "imperative_edsl.h"

#include <iostream>
#include <vector>
#include <string>

using namespace ImperativeEdsl;

std::string arrayIndex(const std::string& a, int i) {
    return a + "[" + std::to_string(i) + "]";
}

template<typename T>
Action<std::string, T, std::vector<T>, int> toArray(const std::string& a) {
    return [a](const Store<std::string, T, std::vector<T>>& s0) -> Store<std::string, T, int> {
        std::vector<Action<std::string, T, std::vector<T>, unit>> ps;
        ps.reserve(s0.value.size());
        for (size_t i = 0; i < s0.value.size(); ++i) {
            ps.push_back(poke2<std::string, T, std::vector<T>>(arrayIndex(a, i), s0.value[i]));
        }
        auto r = mergeN(ps) >> load<std::string, T, std::vector<unit>, int>(static_cast<int>(s0.value.size()));
        return r(Store<std::string, T, std::vector<T>>(s0.memory, s0.value));
    };
}

template<typename T>
Action<std::string, T, int, std::vector<T>> fromArray(const std::string& a) {
    return [a](const Store<std::string, T, int>& s0) -> Store<std::string, T, std::vector<T>> {
        std::vector<Action<std::string, T, int, T>> ps;
        ps.reserve(s0.value);
        for (int i = 0; i < s0.value; ++i) {
            ps.push_back(peek<std::string, T, int>(arrayIndex(a, i)));
        }
        return mergeN(ps)(s0);
    };
}

template<typename T, typename A>
Action<std::string, T, A, std::string> arrayItemRef(
    const std::string& a,
    const std::string& i
) {
    return peek<std::string, T, A>(i) >> 
           dip1<std::string, T, int, std::string>([a](int idx) { return arrayIndex(a, idx); });
}

std::vector<int> sort(const std::vector<int>& xs) {
    auto p =
        load<std::string, int, unit, std::vector<int>>(xs) >>
        toArray<int>("data") >>
        poke<std::string, int>("n") >>
        poke2<std::string, int, unit>("i", 0) >>
        while_do<std::string, int, unit>(
            merge2<std::string, int, unit, int, int, bool>(
                [](int a, int b) { return a != b; },
                peek<std::string, int, unit>("i"),
                peek<std::string, int, unit>("n")
            ),
            peek<std::string, int, unit>("i") >>
            poke<std::string, int>("k") >>
            peeki<std::string, int, unit>(arrayItemRef<int, unit>("data", "i")) >>
            poke<std::string, int>("m") >>
            peek<std::string, int, unit>("i") >>
            dip1<std::string, int, int, int>([](int x) { return x + 1; }) >>
            poke<std::string, int>("j") >>
            while_do<std::string, int, unit>(
                merge2<std::string, int, unit, int, int, bool>(
                    [](int a, int b) { return a != b; },
                    peek<std::string, int, unit>("j"),
                    peek<std::string, int, unit>("n")
                ),
                peeki<std::string, int, unit>(arrayItemRef<int, unit>("data", "j")) >>
                poke<std::string, int>("x") >>
                branch<std::string, int, unit, unit>(
                    merge2<std::string, int, unit, int, int, bool>(
                        [](const int& a, const int& b) { return a < b; },
                        peek<std::string, int, unit>("x"),
                        peek<std::string, int, unit>("m")
                    ),
                    peek<std::string, int, unit>("x") >>
                    poke<std::string, int>("m") >>
                    peek<std::string, int, unit>("j") >>
                    poke<std::string, int>("k"),
                    nop<std::string, int, unit>()
                ) >>
                peek<std::string, int, unit>("j") >>
                dip1<std::string, int, int, int>([](int x) { return x + 1; }) >>
                poke<std::string, int>("j")
            ) >>
            peeki<std::string, int, unit>(arrayItemRef<int, unit>("data", "i")) >>
            pokei<std::string, int>(arrayItemRef<int, int>("data", "k")) >>
            peek<std::string, int, unit>("m") >>
            pokei<std::string, int>(arrayItemRef<int, int>("data", "i")) >>
            peek<std::string, int, unit>("i") >>
            dip1<std::string, int, int, int>([](int x) { return x + 1; }) >>
            poke<std::string, int>("i")
        ) >>
        peek<std::string, int, unit>("n") >>
        fromArray<int>("data");

    auto s = call(p)(initial<std::string, int>());
    return s.value;
}

int main() {
    std::vector<int> data = {64, 25, 12, 22, 11, 90, 18, 5, 33, 77};

    std::cout << "Original array: ";
    for (int x : data) std::cout << x << " ";
    std::cout << std::endl;

    auto sorted = sort(data);

    std::cout << "Sorted array:   ";
    for (int x : sorted) std::cout << x << " ";
    std::cout << std::endl;

    return 0;
}
