#include <fstream>
#include <set>
#include <string>
#include <vector>
enum ButtonType { Append, Multiply, Divide, Rename, Oct, Backspace };
struct Button {
  ButtonType type;
  int value;
  int value2;
};
Button parseButton(std::string s) {
  Button bt;
  switch (s[1]) {
  case '*':
    bt.type = Multiply;
    bt.value = s[2] - '0';
    break;
  case '/':
    bt.type = Divide;
    bt.value = s[2] - '0';
    break;
  case 'b':
    bt.type = Backspace;
    break;
  case 'o':
    bt.type = Oct;
    break;
  default:
    if (s[2] == ']') {
      bt.type = Append;
      bt.value = s[1] - '0';
    } else {
      bt.type = Rename;
      bt.value = s[1] - '0';
      bt.value2 = s[4] - '0';
    }
  }
  return bt;
}
int executeButton(Button b, int x) {
  switch (b.type) {
  case Multiply: {
    return x * b.value;
  }
  case Divide: {
    return x / b.value;
  }
  case Backspace: {
    if (x == 0)
      return 0;
    else
      return x / 10;
  }
  case Oct: {
    int o = 0;
    int place = 1;
    while (x > 0) {
      o += place * (x % 8);
      place *= 10;
      x = x / 8;
    }
    return o;
  }
  case Rename: {
    std::string s = std::to_string(x);
    for (size_t i = 0; i < s.size(); i++) {
      if (s[i] == static_cast<char>('0' + b.value))
        s[i] = static_cast<char>('0' + b.value2);
    }
    return std::stoi(s);
    break;
  }
  case Append: {
    return (x * 10) + b.value;
  }
  }
  return 0;
}
int main() {
  std::ifstream input("input.txt");
  std::string line;
  std::getline(input, line);
  std::vector<Button> bts;
  for (size_t i = 0; i < line.size();) {
    auto idx = line.find(" ", i);
    if (idx == std::string::npos) {
      idx = line.size();
    }
    bts.push_back(parseButton(line.substr(i, idx - i)));
    i += idx - i + 1;
  }
  std::set<int> numbers;
  for (Button &i : bts) {
    numbers.insert(executeButton(i, 0));
    for (Button &j : bts) {
      numbers.insert(executeButton(i, executeButton(j, 0)));
      for (Button &k : bts) {
        numbers.insert(executeButton(k, executeButton(j, executeButton(i, 0))));
      }
    }
  }
  int total = 0;
  for(int n : numbers){
    total += n;
  }
  std::set<int> pre_numbers;
  std::set<int> post_numbers;
  post_numbers.insert(0);
  while(pre_numbers != post_numbers){
    pre_numbers = post_numbers;
    for(Button &b : bts){
      for(const int &i : pre_numbers){
        int n = executeButton(b,i);
        if(n >= 10000) continue;
        post_numbers.insert(executeButton(b, i));
      }
    }
  }
  int total2 = 0;
  for(int n : pre_numbers){
    total2 += n;
  }
  printf("Part1 is: %d\n", total);
  printf("Part 2 is %d", total2);
  return 0;
}
//1179081
//31915
