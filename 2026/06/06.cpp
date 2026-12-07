#include <fstream>
#include <map>
#include <set>
#include <string>
#include <vector>
struct Coord {
  int x;
  int y;
  auto operator<=>(const Coord &) const = default;
};
struct Node {
  unsigned long neighborCount;
  std::set<int> neighbors;
  bool known = false;
  Coord knownPosition;
  std::set<Coord> possiblePositions;
  int distances[3];
};
void parseLine(std::string line, std::map<int, Node> &cons) {
  unsigned long delim = line.find_first_of("-", 0);
  int first = std::stoi(line.substr(0, delim));
  for (size_t i = delim + 1; i < line.size();) {
    auto idx = line.find(",", i);
    if (idx == std::string::npos) {
      idx = line.size();
    }
    int second = std::stoi(line.substr(i, idx - i));
    cons[first].neighbors.insert(second);
    cons[second].neighbors.insert(first);

    i += idx - i + 1;
  }
}

void printNode(auto &c) {
  printf("Node: %d \t Count: %lu\tNeighbors: ", c.first,
         c.second.neighborCount);
  for (const auto &e : c.second.neighbors) {
    printf("%d ", e);
  }
  printf("\n");
}
int printCounter = 0;
// Coord updateBound(Coord self, Coord other) {
//   Coord coord;
//   coord.x.min = std::max(self.x.min - 1, other.x.min - 1);
//   coord.x.max = std::min(self.x.max + 1, other.x.max + 1);
//   coord.y.min = std::max(self.y.min - 1, other.y.min - 1);
//   coord.y.max = std::min(self.y.max + 1, other.y.max + 1);
//   if (printCounter <= 50000) {
//     if (coord.x.min >= -10000) {
//       printf("self: {x: [%d, %d], y: [%d, %d]} \t other: {x: [%d, %d], y:
//       [%d, "
//              "%d]} \t new: {x: [%d, %d], y: [%d, %d]}\n",
//              self.x.min, self.x.max, self.y.min, self.y.max, other.x.min,
//              other.x.max, other.y.min, other.y.max, coord.x.min, coord.x.max,
//              coord.y.min, coord.y.max);
//       printCounter++;
//     }
//   }
//   return coord;
// }
std::vector<Coord> neighborPositions(Coord pos) {
  std::vector<Coord> res;
  res.push_back({pos.x - 1, pos.y});
  res.push_back({pos.x + 1, pos.y});
  res.push_back({pos.x, pos.y - 1});
  res.push_back({pos.x, pos.y + 1});
  return res;
}
bool updateBound(std::map<int, Node> &nodes, Coord pos, int n,
                 std::set<int> &fixed) {
  if (nodes[n].known) {
    return true;
  }
  if (nodes[n].possiblePositions.contains(pos)) {
    nodes[n].known = true;
    nodes[n].knownPosition = pos;
    nodes[n].possiblePositions = std::set<Coord>({pos});
    fixed.insert(n);
    return true;
  } else {
    nodes[n].possiblePositions.insert(pos);
    return false;
  }
  return false;
}
void getKnownsFromPoints(std::map<int, Node> &nodes, int p1, int p2, int p3) {
  int pts[3] = {p1, p2, p3};
  for (int i = 0; i < 3; i++) {
    std::map<int, Node> cp = nodes;
    std::set<int> workingSet;
    cp.erase(pts[i]);
    workingSet.insert(pts[i]);
    int dist = 1;
    while (!cp.empty()) {
      std::set<int> newWorkingSet;
      for (int w : workingSet) {
        for (int n : nodes[w].neighbors) {
          if (cp.contains(n)) {
            nodes[n].distances[i] = dist;
            cp.erase(n);
            newWorkingSet.insert(n);
          }
        }
      }
      dist++;
      workingSet = newWorkingSet;
    }
  }
  Coord c1 = nodes[pts[0]].knownPosition;
  Coord c2 = nodes[pts[1]].knownPosition;
  Coord c3 = nodes[pts[2]].knownPosition;
  for (auto [k, v] : nodes) {
    int dist = nodes[k].distances[0];
    std::vector<Coord> options;
    for (int x = c1.x - dist; x <= c1.x + dist; x++) {
      for (int y = c1.y - dist; y <= c1.y + dist; y++) {
        if (nodes[k].distances[0] == std::abs(c1.x - x) + std::abs(c1.y - y) &&
            nodes[k].distances[1] == std::abs(c2.x - x) + std::abs(c2.y - y) &&
            nodes[k].distances[2] == std::abs(c3.x - x) + std::abs(c3.y - y)) {
          options.push_back({x, y});
        }
      }
    }
    if (options.size() == 1) {
      nodes[k].known = true;
      nodes[k].knownPosition = options[0];
    }
  }
}
int main() {
  std::ifstream file("input.txt");
  std::string line;
  std::map<int, Node> nodes;
  while (std::getline(file, line)) {
    parseLine(line, nodes);
  }
  for (auto &e : nodes) {
    e.second.neighborCount = e.second.neighbors.size();
  }
  // int twoNeigh = 0;
  // for (auto e : nodes) {
  // if (e.second.neighborCount == 2)
  // twoNeigh++;
  // printNode(e);
  // }
  std::vector<int> border;
  std::map<int, Node> copy_of_nodes = nodes;
  for (auto e : nodes) {
    if (e.second.neighborCount < 4)
      border.push_back(e.first);
  }
  for (int i : border) {
    nodes.erase(i);
  }
  while (nodes.size() > 1) {
    std::vector<int> toDel;
    for (auto e : nodes) {
      for (auto n : e.second.neighbors) {
        if (!nodes.contains(n))
          toDel.push_back(e.first);
      }
    }
    for (auto e : toDel) {
      nodes.erase(e);
    }
  }
  printf("part1: ");
  printf("nodes.size(): %lu\t", nodes.size());
  for (auto e : nodes) {
    printNode(e);
  }
  // inject coords:
  nodes = copy_of_nodes;
  for (auto [i, _] : nodes) {
  }
  std::set<int> fixedCoords;
  std::set<int> anyCoords;
  nodes[1].knownPosition = {47, 30};
  nodes[2].knownPosition = {29, 59};
  nodes[3].knownPosition = {56, 35};
  for (int i = 1; i < 4; i++) {
    nodes[i].possiblePositions.insert(nodes[i].knownPosition);
    nodes[i].known = true;
    fixedCoords.insert(i);
    anyCoords.insert(i);
  }
  getKnownsFromPoints(nodes, 1, 2, 3);
  std::vector<int> next;
  for (auto [k, v] : nodes) {
    if (v.known) {
        next.push_back(k);
    }
  }
  getKnownsFromPoints(nodes, next[0], next[1], next[2]);
  getKnownsFromPoints(nodes, next[6], next[5], next[4]);
  getKnownsFromPoints(nodes, next[7], next[8], next[9]);
  getKnownsFromPoints(nodes, next[10], next[11], next[12]);
  
  for (int n : nodes[2026].neighbors) {
    printf("\tPos: %d, %d", nodes[n].knownPosition.x, nodes[n].knownPosition.y);
  }
  int known = 0;
  for(auto [k,v] : nodes){
    if(v.known) known++;
  }
  printf("known: %d/%lu", known, nodes.size());
  printf("\n");
  printf("Part 2: Node 2026 is at %d,%d\n", nodes[2026].knownPosition.x,
         nodes[2026].knownPosition.y);
  return 0;
}
// ( ) -- ( ) -- ( ) -- ( ) -- (x)
//  |      |      |      |      |
// ( ) -- (x) -- ( ) -- ( ) -- ( )
//  |      |      |      |      |
// ( ) -- ( ) -- ( ) -- ( ) -- ( )
//  |      |      |      |      |
// ( ) -- ( ) -- ( ) -- ( ) -- ( )
//  |      |      |      |      |
// ( ) -- ( ) -- (x) -- ( ) -- ( )
