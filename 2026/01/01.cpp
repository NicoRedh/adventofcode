#include<iostream>
#include<fstream>
#include<string>
#include<vector>
#include<algorithm>

struct Count{
  int id;
  int count;
};
bool compareCountBackwards(const Count &a, const Count &b){
  return a.count > b.count;
}
bool compareCount(const Count &a, const Count &b){
  return a.count < b.count;
}
int main(){
  std::ifstream input("./input.txt");
  std::string line;
  std::vector<int> ids;
  while(std::getline(input, line)){
    ids.push_back(std::stoi(line));
  }
  sort(ids.begin(), ids.end());
  std::vector<Count> cts;
  int cur = -1;
  int curCount = 0;
  for(int i = 0; i < ids.size(); i++){
    if (cur == -1) cur = ids.at(i);
    if(cur == ids.at(i)){
     curCount++;
     continue;
    }else{
      cts.push_back({cur, curCount});
      cur = ids.at(i);
      curCount = 1;
    }
  }
  cts.push_back({cur, curCount});
  sort(cts.begin(), cts.end(), compareCountBackwards);
  printf("The result for part 1 is %d\n", cts.at(0).id*cts.at(1).id*cts.at(2).id);
  sort(cts.begin(),cts.end(), compareCount);
  printf("The result for part 2 is %d\n", cts.at(0).id*cts.at(1).id*cts.at(2).id);
  return 0;
}
