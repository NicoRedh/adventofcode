#include <algorithm>
#include <fstream>
#include <iostream>
#include <map>
#include <string>
#include <vector>
// roygbv
std::map<char, int> m = {{'r', 1}, {'o', 2}, {'y', 3},
                         {'g', 4}, {'b', 5}, {'v', 6}};

std::map<char, int> counts = {{'r', 0}, {'o', 0}, {'y', 0},
                              {'g', 0}, {'b', 0}, {'v', 0}};
int distance(char cur, char next) {
  int dist = m.at(cur) - m.at(next);
  if (dist < 0) {
    return -dist;
  } else {
    return 6 - dist;
  }
}
int main() {
  std::ifstream input("./input.txt");
  std::string line;
  std::getline(input, line);
  int total = 0;
  char cur = 'r';
  for (char &c : line) {
    total += distance(cur, c);
    cur = c;
  }
  printf("For Part 1, the total amounts to %d\n", total);
  for (char &c : line) {
    counts.at(c)++;
  }
  int dist2 = 6;
  for (auto &item : counts) {
    if (item.second > 0)
      dist2 += 6 * (item.second - 1);
  }
  printf("\n");
  std::string rev = "rvbgyo";
  std::string non_zeros = "";
  for (auto &c : rev) {
    if (counts.at(c) != 0)
      non_zeros.append(1, c);
  }
  for (unsigned long i = 0; i < (non_zeros.length() - 1); i++) {
    dist2 += distance(non_zeros[i], non_zeros[i + 1]);
  }

  printf("\nFor Part 2, the total amounts to %d\n", dist2);
  input.close();
  return 0;
}
