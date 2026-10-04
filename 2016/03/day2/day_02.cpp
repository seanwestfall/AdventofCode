#include <iostream>

bool valid(long long a, long long b, long long c) {
    return a + b > c && a + c > b && b + c > a;
}

int main() {
    long long sides[3][3];
    int possible = 0;

    while (std::cin >> sides[0][0] >> sides[0][1] >> sides[0][2]
                    >> sides[1][0] >> sides[1][1] >> sides[1][2]
                    >> sides[2][0] >> sides[2][1] >> sides[2][2]) {
        for (int col = 0; col < 3; ++col) {
            if (valid(sides[0][col], sides[1][col], sides[2][col])) {
                ++possible;
            }
        }
    }

    std::cout << possible << '\n';
}
