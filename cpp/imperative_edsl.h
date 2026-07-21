#ifndef IMPERATIVE_EDSL_H
#define IMPERATIVE_EDSL_H

#include <map>
#include <vector>
#include <functional>
#include <algorithm>
#include <iostream>

namespace ImperativeEdsl {

namespace map {
    template<typename K, typename V>
    std::map<K, V> unionl(const std::map<K, V>& m2, const std::map<K, V>& m1) {
        std::map<K, V> result = m1;
        for (const auto& [k, v] : m2) {
            result[k] = v;
        }
        return result;
    }

    template<typename K, typename V>
    std::map<K, V> without(const std::map<K, V>& m, const std::vector<K>& keys) {
        std::map<K, V> result = m;
        for (const auto& k : keys) {
            result.erase(k);
        }
        return result;
    }

    template<typename K, typename V>
    std::map<K, V> restrict(const std::map<K, V>& m, const std::vector<K>& keys) {
        std::map<K, V> result;
        for (const auto& k : keys) {
            auto it = m.find(k);
            if (it != m.end()) {
                result[k] = it->second;
            }
        }
        return result;
    }
}

struct unit {};

template<typename K, typename V, typename A>
struct Store {
    std::map<K, V> memory;
    A value;

    Store() : value(A{}) {}
    Store(const std::map<K, V>& m, const A& v) : memory(m), value(v) {}
};

template<typename K, typename V>
Store<K, V, unit> initial() { return {}; }

template<typename K, typename V, typename A, typename B>
using Action = std::function<Store<K, V, B>(const Store<K, V, A>&)>;

template<typename K, typename V, typename A>
Action<K, V, A, V> peek(const K& k) {
    return [k](const Store<K, V, A>& s) -> Store<K, V, V> {
        return Store<K, V, V>({}, s.memory.at(k));
    };
}

template<typename K, typename V>
Action<K, V, V, unit> poke(const K& k) {
    return [k](const Store<K, V, V>& s) -> Store<K, V, unit> {
        return Store<K, V, unit>({{k, s.value}}, unit{});
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, unit> poke2(const K& k, const V& v) {
    return [k, v](const Store<K, V, A>&) -> Store<K, V, unit> {
        return Store<K, V, unit>({{k, v}}, unit{});
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, bool> exists(const K& k) {
    return [k](const Store<K, V, A>& s) -> Store<K, V, bool> {
        return Store<K, V, bool>({}, s.memory.find(k) != s.memory.end());
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, V> peek2(const K& k, const V& defaultValue) {
    return [k, defaultValue](const Store<K, V, A>& s) -> Store<K, V, V> {
        auto it = s.memory.find(k);
        return Store<K, V, V>({}, it != s.memory.end() ? it->second : defaultValue);
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, V> peeki(const Action<K, V, A, K>& getKey) {
    return [getKey](const Store<K, V, A>& s) -> Store<K, V, V> {
        auto [ds, k] = getKey(s);
        return Store<K, V, V>(ds, s.memory.at(k));
    };
}

template<typename K, typename V>
Action<K, V, V, unit> pokei(const Action<K, V, V, K>& getKey) {
    return [getKey](const Store<K, V, V>& s) -> Store<K, V, unit> {
        auto [ds, k] = getKey(s);
        auto changes = map::unionl(ds, std::map<K, V>{{k, s.value}});
        return Store<K, V, unit>(changes, unit{});
    };
}

template<typename K, typename V, typename T, typename A>
Action<K, V, T, A> load(const A& x) {
    return [x](const Store<K, V, T>&) -> Store<K, V, A> {
        return Store<K, V, A>({}, x);
    };
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> dip1(const std::function<B(const A&)>& f) {
    return [f](const Store<K, V, A>& s) -> Store<K, V, B> {
        return Store<K, V, B>({}, f(s.value));
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, A> nop() {
    return [](const Store<K, V, A>& s) -> Store<K, V, A> {
        return s;
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, unit> ignore() {
    return load<K, V, A, unit>(unit{});
}

template<typename K, typename V, typename A, typename B, typename C>
Action<K, V, A, C> operator>>(
    const Action<K, V, A, B>& f,
    const Action<K, V, B, C>& g
) {
    return [f, g](const Store<K, V, A>& s0) -> Store<K, V, C> {
        auto [ds0, y] = f(s0);
        auto s1 = Store<K, V, B>(map::unionl(ds0, s0.memory), y);
        auto [ds1, z] = g(s1);
        return Store<K, V, C>(map::unionl(ds1, ds0), z);
    };
}

template<typename K, typename V, typename T, typename A, typename B, typename C>
Action<K, V, T, C> merge2(
    const std::function<C(const A&, const B&)>& op,
    const Action<K, V, T, A>& f,
    const Action<K, V, T, B>& g
) {
    return [op, f, g](const Store<K, V, T>& s0) -> Store<K, V, C> {
        auto [ds0, y] = f(s0);
        auto s1 = Store<K, V, T>(map::unionl(ds0, s0.memory), s0.value);
        auto [ds1, z] = g(s1);
        return Store<K, V, C>(map::unionl(ds1, ds0), op(y, z));
    };
}

template<typename K, typename V, typename T, typename A>
Action<K, V, T, std::vector<A>> mergeN(const std::vector<Action<K, V, T, A>>& actions) {
    Action<K, V, T, std::vector<A>> result = load<K, V, T, std::vector<A>>(std::vector<A>{});

    for (auto it = actions.rbegin(); it != actions.rend(); ++it) {
        result = merge2<K, V, T, A, std::vector<A>, std::vector<A>>(
            [](const A& x, const std::vector<A>& xs) {
                std::vector<A> result = xs;
                result.insert(result.begin(), x);
                return result;
            },
            *it,
            result
        );
    }

    return result;
}

template<typename K, typename V, typename T, typename A>
Action<K, V, T, std::vector<A>> callN(const std::vector<Action<K, V, T, A>>& actions) {
    std::vector<Action<K, V, T, A>> called;
    called.reserve(actions.size());
    for (const auto& action : actions) {
        called.push_back(call(action));
    }
    return mergeN(called);
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> call(const Action<K, V, A, B>& action) {
    return [action](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [_, y] = action(s0);
        return Store<K, V, B>({}, y);
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, A> sequential(const std::vector<Action<K, V, A, A>>& actions) {
    Action<K, V, A, A> result = nop<K, V, A>();
    for (const auto& action : actions) {
        result = result >> action;
    }
    return result;
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> hiding(
    const std::vector<K>& keys,
    const Action<K, V, A, B>& action
) {
    return [keys, action](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [ds, y] = action(s0);
        return Store<K, V, B>(map::without(ds, keys), y);
    };
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> keeping(
    const std::vector<K>& keys,
    const Action<K, V, A, B>& action
) {
    return [keys, action](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [ds, y] = action(s0);
        return Store<K, V, B>(map::restrict(ds, keys), y);
    };
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> branch(
    const Action<K, V, A, bool>& condition,
    const Action<K, V, A, B>& thenAction,
    const Action<K, V, A, B>& elseAction
) {
    return [condition, thenAction, elseAction](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [ds0, b] = condition(s0);
        auto s1 = Store<K, V, A>(map::unionl(ds0, s0.memory), s0.value);
        const auto& chosen = b ? thenAction : elseAction;
        auto [ds1, y] = chosen(s1);
        return Store<K, V, B>(map::unionl(ds1, ds0), y);
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, A> while_do(
    const Action<K, V, A, bool>& condition,
    const Action<K, V, A, A>& body
) {
    return [condition, body](const Store<K, V, A>& s0) -> Store<K, V, A> {
        Store<K, V, A> current = s0;
        std::map<K, V> delta {};
        while (true) {
            const auto [ds0, b] = condition(current);
            delta = map::unionl(ds0, delta);

            if (!b) {
                return Store<K, V, A>(delta, current.value);
            }

            const auto s1 = Store<K, V, A>(map::unionl(ds0, current.memory), current.value);
            const auto [ds1, y] = body(s1);
            delta = map::unionl(ds1, delta);
            current = Store<K, V, A>(map::unionl(ds1, s1.memory), y);
        }
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, A> debugMemory(const std::string& label)
{
    return [label](const Store<K, V, A>& s0) -> Store<K, V, A> {
        std::cout << label;

        for (auto const [k, v] : s0.memory) {
            std::cout << " " << k << "=" << v;
        }

        std::cout << std::endl;

        return { {}, s0.value };
    };
}

} // namespace ImperativeEdsl

#endif // IMPERATIVE_EDSL_H
