#include <algorithm>
#include <assert.h>
#include <cctype>
#include <fstream>
#include <set>
#include <string>
#include <vector>
#define DEBUG 0

bool testSeq(std::string seq, std::string line) {
  size_t seqLength = seq.size();
  for (size_t i = 0; i < line.length(); i++) {
    if (seq[i % seqLength] != line[i] && line[i] != '?') {
#if DEBUG
      printf(
          "\tFor the line: %s the sequence %s was tested and returned false\n",
          line.c_str(), seq.c_str());
#endif
      return false;
    }
  }
#if DEBUG
  printf("\tFor the line: %s the sequence %s was tested and returned true\n",
         line.c_str(), seq.c_str());
#endif
  return true;
}

int trySeqs(size_t size, std::set<char> uniqueChars, std::string line) {
  if (size == line.size())
    return size;
  std::string prefix = line.substr(0, size);
#if DEBUG
  printf("line: %s\tsize: %lu\t\n", line.c_str(), size);
  printf("\t prefix after substring: %s\n", prefix.c_str());
#endif
  assert(prefix.size() == size);
  std::vector<size_t> blankIdx;
  for (size_t i = 0; i < size; i++) {
    if (line[i] == '?')
      blankIdx.push_back(i);
  }
  size_t noOfBlankIdx = blankIdx.size();
  if (noOfBlankIdx == 0) {
    if (testSeq(prefix, line))
      return size;
    else
      return trySeqs(size + 1, uniqueChars, line);
  }
  std::vector<char> bucket;
  for (const char &c : uniqueChars) {
    for (size_t i = 0; i < noOfBlankIdx; i++) {
      bucket.push_back(c);
    }
  }
  size_t bucketSize = bucket.size();
  std::vector<bool> mask;
  for (size_t i = 0; i < bucketSize; i++) {
    if (i < noOfBlankIdx)
      mask.push_back(true);
    else
      mask.push_back(false);
  }
  do {
#if DEBUG
    printf("\t\t");
    for (const bool &e : mask) {
      printf("%b", e);
    }
    printf("\n\t\t");
    for (const char &e : bucket) {
      printf("%c", e);
    }
#endif
    std::vector<char> blankChoice;
    for (size_t i = 0; i < bucketSize; i++) {
      if (mask.at(i))
        blankChoice.push_back(bucket[i]);
    }
    do {
      for (size_t i = 0; i < blankIdx.size(); i++) {
        prefix[blankIdx.at(i)] = blankChoice[i];
      }
#if DEBUG
      printf("\n");
      printf("\t\t prefix permutation: %s\t", prefix.c_str());
      for (const char &c : prefix) {
        printf("%c", c);
      }
      printf("\n");
#endif

      if (testSeq(prefix, line))
        return size;
    } while (std::next_permutation(blankIdx.begin(), blankIdx.end()));
  } while (std::prev_permutation(mask.begin(), mask.end()));
  return trySeqs(size + 1, uniqueChars, line);
}

int getInstructions(std::string line) {
  std::set<char> charsInLine;
  for (char &c : line) {
    if (c != '?') {
      charsInLine.insert(c);
    }
  }
  if (charsInLine.size() <= 1)
    return 1;
#if DEBUG
  printf("charsInLine.size(): %lu\n", charsInLine.size());
  printf("charsInLine: ");
  for (const char &e : charsInLine) {
    printf("%c", e);
  }
  printf("\n");
#endif
  return trySeqs(charsInLine.size(), charsInLine, line);
}
bool checkCoarse(std::string line, size_t size) {
  std::string prefix = line.substr(0, size);
  for (size_t i = size; i < line.size(); i += size) {
    for (size_t j = 0; j < size && i + j < line.size(); j++) {
      char c = line[i + j];
      if(c == '?') continue;
      else if(prefix[j] == '?') prefix[j] = c;
      else if(c != prefix[j]) return false;
    }
  }
  return true;
}
int part_two(std::string line, std::set<char> uniqueChars) {
  for (size_t i = uniqueChars.size(); i < line.size(); i++) {
    if(checkCoarse(line, i)) return i; 
  }
  return line.size();
}
int main() {
  std::ifstream input("./input.txt");
  std::vector<std::string> lines;
  std::string line;
  while (getline(input, line)) {
    lines.push_back(line);
  }
  int instructions = 0;
  for (auto &line : lines) {
    int x = getInstructions(line);
    instructions += x;
  }
  printf("The answer for part 1 is %d\n", instructions);
  std::string fullLine;
  for (std::string &line : lines) {
    line.erase(std::remove_if(line.begin(), line.end(), ::isspace), line.end());
    fullLine += line;
  }
  std::set<char> uniqueChars;
  for(char &e : fullLine){
    if(e != '?') uniqueChars.insert(e);
  }
  printf("The answer for part 2 is %d\n", part_two(fullLine, uniqueChars));
  return 0;
}
