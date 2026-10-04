#include <iostream>

int main() {
    long long a, b, c;
    int possible = 0;

    while (std::cin >> a >> b >> c) {
        if (a + b > c && a + c > b && b + c > a) {
            ++possible;
        }
    }

    std::cout << possible << '\n';
}
