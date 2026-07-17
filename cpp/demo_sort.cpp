#include "imperative_edsl.h"

#include <iostream>
#include <vector>
#include <string>

using namespace ImperativeEdsl;

std::string arrayIndex(const std::string& s, int i) {
    return s + "[" + std::to_string(i) + "]";
}

template<typename T>
Action<std::string, T, std::vector<T>, int> toArray(const std::string& s) {
    return [s](const Store<std::string, T, std::vector<T>>& store) -> Store<std::string, T, int> {
        std::vector<Action<std::string, T, std::vector<T>, unit>> actions;
        actions.reserve(store.value.size());
        for (size_t i = 0; i < store.value.size(); ++i) {
            actions.push_back(poke2<std::string, T, std::vector<T>>(arrayIndex(s, i), store.value[i]));
        }
        auto result = mergeN(actions) >> load<std::string, T, std::vector<unit>, int>(static_cast<int>(store.value.size()));
        return result(Store<std::string, T, std::vector<T>>(store.memory, store.value));
    };
}

template<typename T>
Action<std::string, T, int, std::vector<T>> fromArray(const std::string& s) {
    return [s](const Store<std::string, T, int>& store) -> Store<std::string, T, std::vector<T>> {
        std::vector<Action<std::string, T, int, T>> actions;
        actions.reserve(store.value);
        for (int i = 0; i < store.value; ++i) {
            actions.push_back(peek<std::string, T, int>(arrayIndex(s, i)));
        }
        return mergeN(actions)(store);
    };
}

template<typename T, typename A>
Action<std::string, T, A, std::string> arrayItemRef(
    const std::string& arrayName,
    const std::string& indexName
) {
    return peek<std::string, T, A>(indexName) >> 
           dip1<std::string, T, int, std::string>([arrayName](int idx) { return arrayIndex(arrayName, idx); });
}

std::vector<int> sort(const std::vector<int>& xs) {
    auto sortAction =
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

    auto result = call(sortAction)(initial<std::string, int>());
    return result.value;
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
