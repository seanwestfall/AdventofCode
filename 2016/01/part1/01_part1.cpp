#include <iostream>
#include <string>
#include <sstream>
#include <cmath>

int main() {
    // Your specific puzzle input
    std::string input = "R4, R3, L3, L2, L1, R1, L1, R2, R3, L5, L5, R4, L4, R2, R4, L3, R3, L3, R3, R4, R2, L1, R2, L3, L2, L1, R3, R5, L1, L4, R2, L4, R3, R1, R2, L5, R2, L189, R5, L5, R52, R3, L1, R4, R5, R1, R4, L1, L3, R2, L2, L3, R4, R3, L2, L5, R4, R5, L2, R2, L1, L3, R3, L4, R4, R5, L1, L1, R3, L5, L2, R76, R2, R2, L1, L3, R189, L3, L4, L1, L3, R5, R4, L1, R1, L1, L1, R2, L4, R2, L5, L5, L5, R2, L4, L5, R4, R4, R5, L5, R3, L1, L3, L1, L1, L3, L4, R5, L3, R5, R3, R3, L5, L5, R3, R4, L3, R3, R1, R3, R2, R2, L1, R1, L3, L3, L3, L1, R2, L1, R4, R4, L1, L1, R3, R3, R4, R1, L5, L2, R2, R3, R2, L3, R4, L5, R1, R4, R5, R4, L4, R1, L3, R1, R3, L2, L3, R1, L2, R3, L3, L1, L3, R4, L4, L5, R3, R5, R4, R1, L2, R3, R5, L5, L4, L1, L1";

    std::stringstream ss(input);
    std::string token;
    
    int x = 0;
    int y = 0;
    
    // 0 = North, 1 = East, 2 = South, 3 = West
    int direction = 0; 

    while (std::getline(ss, token, ',')) {
        // Remove leading spaces that come after the commas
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
            direction = (direction + 3) % 4; // Same as -1, but avoids negative modulo issues
        }

        // Move in the current direction
        switch (direction) {
            case 0: y += distance; break; // North
            case 1: x += distance; break; // East
            case 2: y -= distance; break; // South
            case 3: x -= distance; break; // West
        }
    }

    // Calculate Manhattan distance
    int totalDistance = std::abs(x) + std::abs(y);

    std::cout << "Distance to Easter Bunny HQ: " << totalDistance << " blocks." << std::endl;

    return 0;
}

