#include <fstream>
#include <vector>
int rec_squares(int currentCount, std::vector<std::vector<int>> map,
                int squareSize) {
  if (squareSize <= 1)
    return currentCount;
  int width = map[0].size();
  int height = map.size();
  for (int i = 0; i < height && i + squareSize < height; i++) {
    for (int j = 0; j < width && j + squareSize < width; j++) {
      if (map[i][j] == 1 && map[i + squareSize][j] == 1 &&
          map[i][j + squareSize] == 1 &&
          map[i + squareSize][j + squareSize] == 1) {
        currentCount++;
      }
    }
  }
  return rec_squares(currentCount, map, squareSize - 1);
}
int rec_rot_squares(int currentCount, std::vector<std::vector<int>> map,
                    int squareSize) {
  if (squareSize <= 1)
    return currentCount;

  int width = map[0].size();
  int height = map.size();
  for (int i = 0; i < height && i + squareSize < height; i++) {
    for (int j = 0; j < width && j + squareSize < width; j++) {
      for (int k = 0; k < squareSize; k++) {
        if (map[i][j + k] == 1                                // top
            && map[i + k][j + squareSize] == 1                // right
            && map[i + (squareSize - k)][j] == 1              // left
            && map[i + squareSize][j + (squareSize - k)] == 1 // bottom
        ) {
          currentCount++;
        }
      }
    }
  }
  return rec_rot_squares(currentCount, map, squareSize - 1);
}
int main() {
  std::ifstream file("input.txt");
  std::string line;
  std::vector<std::vector<int>> rows;
  while (std::getline(file, line)) {
    std::vector<int> row;
    for (unsigned long i = 0; i < line.length(); i++) {
      row.push_back(line[i] == '#' ? 1 : 0);
    }
    rows.push_back(row);
  }
  int part1 = rec_squares(0, rows, std::min(rows[0].size(), rows.size()) - 1);
  printf("The result for part 1 is %d\n", part1);
  int part2 = rec_rot_squares(0, rows, std::min(rows[0].size(), rows.size()) - 1);
  printf("The result for part 2 is %d\n", part2);
  file.close();
  return 0;
}
