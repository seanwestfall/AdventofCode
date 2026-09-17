#include <iostream>
#include <string>
#include <sstream>
#include <cmath>
#include <set>
#include <utility>

int main() {
    std::string input = "R4, R3, L3, L2, L1, R1, L1, R2, R3, L5, L5, R4, L4, R2, R4, L3, R3, L3, R3, R4, R2, L1, R2, L3, L2, L1, R3, R5, L1, L4, R2, L4, R3, R1, R2, L5, R2, L189, R5, L5, R52, R3, L1, R4, R5, R1, R4, L1, L3, R2, L2, L3, R4, R3, L2, L5, R4, R5, L2, R2, L1, L3, R3, L4, R4, R5, L1, L1, R3, L5, L2, R76, R2, R2, L1, L3, R189, L3, L4, L1, L3, R5, R4, L1, R1, L1, L1, R2, L4, R2, L5, L5, L5, R2, L4, L5, R4, R4, R5, L5, R3, L1, L3, L1, L1, L3, L4, R5, L3, R5, R3, R3, L5, L5, R3, R4, L3, R3, R1, R3, R2, R2, L1, R1, L3, L3, L3, L1, R2, L1, R4, R4, L1, L1, R3, R3, R4, R1, L5, L2, R2, R3, R2, L3, R4, L5, R1, R4, R5, R4, L4, R1, L3, R1, R3, L2, L3, R1, L2, R3, L3, L1, L3, R4, L4, L5, R3, R5, R4, R1, L2, R3, R5, L5, L4, L1, L1";

    std::stringstream ss(input);
    std::string token;
    
    int x = 0;
    int y = 0;
    int direction = 0; // 0 = North, 1 = East, 2 = South, 3 = West
    
    // Set to keep track of all coordinates we have visited
    std::set<std::pair<int, int>> visited;
    visited.insert({0, 0}); // Mark the starting location as visited

    while (std::getline(ss, token, ',')) {
        size_t start = token.find_first_not_of(" ");
        if (start != std::string::npos) {
            token = token.substr(start);
        }

        char turn = token[0];
        int distance = std::stoi(token.substr(1));

        // Update direction
        if (turn == 'R') {
            direction = (direction + 1) % 4;
        } else if (turn == 'L') {
            direction = (direction + 3) % 4;
        }

        // Move step-by-step
        for (int i = 0; i < distance; ++i) {
            switch (direction) {
                case 0: y += 1; break; // North
                case 1: x += 1; break; // East
                case 2: y -= 1; break; // South
                case 3: x -= 1; break; // West
            }
            
            // Check if we've been here before
            if (visited.count({x, y})) {
                int totalDistance = std::abs(x) + std::abs(y);
                std::cout << "Distance to first location visited twice: " << totalDistance << " blocks." << std::endl;
                return 0; // We found it, so we can exit the program early
            }
            
            // Otherwise, add this new location to our visited set
            visited.insert({x, y});
        }
    }

    std::cout << "No location was visited twice." << std::endl;
    return 0;
}
