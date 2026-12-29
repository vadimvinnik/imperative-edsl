#ifndef IMPERATIVE_EDSL_H
#define IMPERATIVE_EDSL_H

#include <map>
#include <vector>
#include <functional>
#include <algorithm>
#include <iostream>
#include <string>

namespace ImperativeEdsl {

namespace map {
    template<typename K, typename V>
    std::map<K, V> unionl(const std::map<K, V>& m2, const std::map<K, V>& m1) {
        std::map<K, V> r = m1;
        for (const auto& [k, v] : m2) {
            r[k] = v;
        }
        return r;
    }

    template<typename K, typename V>
    std::map<K, V> without(const std::map<K, V>& m, const std::vector<K>& ks) {
        std::map<K, V> r = m;
        for (const auto& k : ks) {
            r.erase(k);
        }
        return r;
    }

    template<typename K, typename V>
    std::map<K, V> restrict(const std::map<K, V>& m, const std::vector<K>& ks) {
        std::map<K, V> r;
        for (const auto& k : ks) {
            auto it = m.find(k);
            if (it != m.end()) {
                r[k] = it->second;
            }
        }
        return r;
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

template<typename K, typename V, typename A = unit>
Store<K, V, A> initial() { return {}; }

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
Action<K, V, A, V> peek2(const K& k, const V& v0) {
    return [k, v0](const Store<K, V, A>& s) -> Store<K, V, V> {
        auto it = s.memory.find(k);
        return Store<K, V, V>({}, it != s.memory.end() ? it->second : v0);
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, V> peeki(const Action<K, V, A, K>& getKey) {
    return [getKey](const Store<K, V, A>& s) -> Store<K, V, V> {
        auto [d, k] = getKey(s);
        return Store<K, V, V>(d, s.memory.at(k));
    };
}

template<typename K, typename V>
Action<K, V, V, unit> pokei(const Action<K, V, V, K>& getKey) {
    return [getKey](const Store<K, V, V>& s) -> Store<K, V, unit> {
        auto [d, k] = getKey(s);
        return Store<K, V, unit>(map::unionl(std::map<K, V>{{k, s.value}}, d), unit{});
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
        auto [d0, y] = f(s0);
        auto s1 = Store<K, V, B>(map::unionl(d0, s0.memory), y);
        auto [d1, z] = g(s1);
        return Store<K, V, C>(map::unionl(d1, d0), z);
    };
}

template<typename K, typename V, typename T, typename A, typename B, typename C>
Action<K, V, T, C> merge2(
    const std::function<C(const A&, const B&)>& op,
    const Action<K, V, T, A>& f,
    const Action<K, V, T, B>& g
) {
    return [op, f, g](const Store<K, V, T>& s0) -> Store<K, V, C> {
        auto [d0, y] = f(s0);
        auto s1 = Store<K, V, T>(map::unionl(d0, s0.memory), s0.value);
        auto [d1, z] = g(s1);
        return Store<K, V, C>(map::unionl(d1, d0), op(y, z));
    };
}

template<typename K, typename V, typename T, typename A>
Action<K, V, T, std::vector<A>> mergeN(const std::vector<Action<K, V, T, A>>& ps) {
    Action<K, V, T, std::vector<A>> r = load<K, V, T, std::vector<A>>(std::vector<A>{});

    for (auto it = ps.rbegin(); it != ps.rend(); ++it) {
        r = merge2<K, V, T, A, std::vector<A>, std::vector<A>>(
            [](const A& x, const std::vector<A>& xs) {
                std::vector<A> r = xs;
                r.insert(r.begin(), x);
                return r;
            },
            *it,
            r
        );
    }

    return r;
}

template<typename K, typename V, typename T, typename A>
Action<K, V, T, std::vector<A>> callN(const std::vector<Action<K, V, T, A>>& ps) {
    std::vector<Action<K, V, T, A>> qs;
    qs.reserve(ps.size());
    for (const auto& p : ps) {
        qs.push_back(call(p));
    }
    return mergeN(qs);
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> call(const Action<K, V, A, B>& p) {
    return [p](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [_, y] = p(s0);
        return Store<K, V, B>({}, y);
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, A> sequential(const std::vector<Action<K, V, A, A>>& ps) {
    Action<K, V, A, A> r = nop<K, V, A>();
    for (const auto& p : ps) {
        r = r >> p;
    }
    return r;
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> hiding(
    const std::vector<K>& ks,
    const Action<K, V, A, B>& p
) {
    return [ks, p](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [d, y] = p(s0);
        return Store<K, V, B>(map::without(d, ks), y);
    };
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> keeping(
    const std::vector<K>& ks,
    const Action<K, V, A, B>& p
) {
    return [ks, p](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [d, y] = p(s0);
        return Store<K, V, B>(map::restrict(d, ks), y);
    };
}

template<typename K, typename V, typename A, typename B>
Action<K, V, A, B> branch(
    const Action<K, V, A, bool>& c,
    const Action<K, V, A, B>& p,
    const Action<K, V, A, B>& q
) {
    return [c, p, q](const Store<K, V, A>& s0) -> Store<K, V, B> {
        auto [d0, b] = c(s0);
        auto s1 = Store<K, V, A>(map::unionl(d0, s0.memory), s0.value);
        const auto& r = b ? p : q;
        auto [d1, y] = r(s1);
        return Store<K, V, B>(map::unionl(d1, d0), y);
    };
}

template<typename K, typename V, typename A>
Action<K, V, A, A> while_do(
    const Action<K, V, A, bool>& c,
    const Action<K, V, A, A>& p
) {
    return [c, p](const Store<K, V, A>& s0) -> Store<K, V, A> {
        Store<K, V, A> s = s0;
        std::map<K, V> d {};
        while (true) {
            const auto [d0, b] = c(s);
            d = map::unionl(d0, d);

            if (!b) {
                return Store<K, V, A>(d, s.value);
            }

            const auto s1 = Store<K, V, A>(map::unionl(d0, s.memory), s.value);
            const auto [d1, y] = p(s1);
            d = map::unionl(d1, d);
            s = Store<K, V, A>(map::unionl(d1, s1.memory), y);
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
