#include "utils.hpp"

#include <unistd.h>
#include <sys/stat.h>
#include <sys/mman.h>
#include <sys/sysinfo.h>
#include "signal.h"
#include <dirent.h>

#include <cstdarg>

#include "intrinsics.hpp"

#include <filesystem>
namespace fs = std::filesystem;

// ======================================
// OS

String OS_GetAbsolutePath(String path,Arena* out){
  char buffer[PATH_MAX+1];
  char* ptr = realpath(StaticFormat("%.*s",UN(path)),buffer);

  String res = PushString(out,"%s",ptr);
  return res;
}

String OS_NormalizePath(String in,Arena* out){
  fs::path path(CS(in));

  path = fs::absolute(path);
  path = path.lexically_normal();

  String res = PushString(out,"%s",path.c_str());

  if(res.data[res.size - 1] == '/'){
    res.size -= 1;
  }

  return res;
}

Array<String> OS_GetFilenamesInsideDir(String dirPath,Arena* out){
   DIR* dir = opendir(StaticFormat("%.*s",UN(dirPath))); // Make sure it's zero terminated

   if(dir == nullptr){
      return {};
   }

   // Count number of files
   int amount = 0;
   while(1){      
      dirent* d = readdir(dir);

      if(d == nullptr){
         break;
      }
      
      if(d->d_name[0] == '.' && d->d_name[1] == '\0'){
         continue;
      }
      if(d->d_name[0] == '.' && d->d_name[1] == '.' && d->d_name[2] == '\0'){
         continue;
      }

      amount += 1;
   }

   Array<String> arr = PushArray<String>(out,amount);

   rewinddir(dir);

   int index = 0;
   while(1){      
      dirent* d = readdir(dir);

      if(d == nullptr){
         break;
      }

      if(d->d_name[0] == '.' && d->d_name[1] == '\0'){
         continue;
      }
      if(d->d_name[0] == '.' && d->d_name[1] == '.' && d->d_name[2] == '\0'){
         continue;
      }

      arr[index] = PushString(out,"%s",d->d_name);
      index += 1;
   }
   
   return arr;
}

void OS_SetScriptPermissions(FILE* file){
  int fileId = fileno(file);
  fchmod(fileId,S_IRWXU | S_IRGRP | S_IXGRP | S_IROTH | S_IXOTH);
}

bool OS_RemoveDirectory(const char* path){
  return fs::remove_all(path) > 0;
}

long int OS_GetFileSize(FILE* file){
  long int mark = ftell(file);

  fseek(file,0,SEEK_END);
  long int size = ftell(file);

  fseek(file,mark,SEEK_SET);

  return size;
}

char* OS_GetCurrentDirectory(){
  // TODO: Maybe receive arena and remove use of static buffer
  static char buffer[PATH_MAX];
  buffer[0] = '\0';
  char* res = getcwd(buffer,PATH_MAX);

  return res;
}

void OS_MakeDirectory(const char* path){
  mkdir(path, S_IRWXU | S_IRWXG | S_IROTH | S_IXOTH);
}

void OS_CreateDirectories(const char* path){
  char buffer[PATH_MAX];
  memset(buffer,0,PATH_MAX);

 for(int i = 0; path[i]; i++){
    buffer[i] = path[i];

    if(path[i] == '/'){
      DIR* dir = opendir(buffer);
      if(!dir && errno == ENOENT){
        OS_MakeDirectory(buffer);
      }
      if(dir){
        closedir(dir);
      }
    }
  }

  DIR* dir = opendir(buffer);
  if(!dir && errno == ENOENT){
    OS_MakeDirectory(buffer);
  }
  if(dir){
    closedir(dir);
  }
}

String OS_ExtractFilenameOnly(String filepath){
  int i;
  for(i = filepath.size - 1; i >= 0; i--){
    if(filepath[i] == '/'){
      break;
    }
  }

  String res = {};
  res.data = &filepath.data[i + 1];
  res.size = filepath.size - (i + 1);
  return res;
}

String OS_GetFilename(String fullpath){
  const char* lastGood = fullpath.data;
  const char* ptr = fullpath.data;

  int size = fullpath.size;

  for(int index = 0; index < size; index += 1){
    if(ptr[index] == '/'){
      lastGood = &ptr[index] + 1;
    }
  }

  String res = {};
  res.data = lastGood;
  res.size = fullpath.data + fullpath.size - lastGood;

  return res;
}











// Start of memory ============================================================

#if defined(__SANITIZE_ADDRESS__)
#pragma message "Using address sanitizer"
const char* __asan_default_options() { return "detect_leaks=0"; }
#endif

// Arena Usage recording and reporting. Mostly some statistics to figure out how much memory our program is used and if some function is doing something odd

//static Arena debugArena; 

struct ArenaInfo{
  Arena* arena;
  size_t used;
};
  
struct FunctionPos{
  const char* file;
  const char* functionName;
  int line;
};

struct FunctionAllocationInfo{
  FunctionPos pos;
  size_t memoryUsed;
};

Arena* contextArenas[2];
Arena singleUseCasesArenas[8];

u8 singleUseArenaBeingUsed = 0;

Arena* GetArena(Arena* diff){
  if(contextArenas[0] != diff){
    return contextArenas[0];
  }

  Assert(contextArenas[1] != diff);
  return contextArenas[1];
}

Arena* GetArena2(Arena* diff,Arena* diff2){
  if(diff == diff2){
    return GetArena(diff);
  }
  if(diff == nullptr){
    return GetArena(diff2);
  }
  if(diff2 == nullptr){
    return GetArena(diff);
  }

  // At this point diff and diff2 must be different and non null
  if(contextArenas[0] != diff && contextArenas[0] != diff2){
    return contextArenas[0];
  }

  if(contextArenas[1] != diff && contextArenas[1] != diff2){
    return contextArenas[1];
  }

  printf("Ran out of temporary arenas\n");
  ENTER_DEBUG();
  return nullptr;
}

Arena* GetSingleUseArena(){
  for(int i = 0; i < 8; i += 1){
    int index = (1 << i);
    if(singleUseArenaBeingUsed & index){
      continue;
    }
    
    singleUseArenaBeingUsed |= index;
    return &singleUseCasesArenas[i];
  }

  printf("Ran out of single use arenas\n");
  ENTER_DEBUG();
  return nullptr;
}

void FreeSingleUseArena(Arena* arena){
  arena->used = 0;

  int index = (arena - singleUseCasesArenas);

  Assert(index >= 0 && index <= 8);
  singleUseArenaBeingUsed &= ~(1 << index);
}

int GetPageSize(){
  static int pageSize = 0;

  if(pageSize == 0){
    pageSize = getpagesize();
  }

  return pageSize;
}

int AlignToNextPage(int amount){
  int pages = ((amount - 1) / GetPageSize()) + 1;
  int aligned = pages * GetPageSize();
  return aligned;
}

static int pagesAllocated = 0;
static int pagesDeallocated = 0;

void* AllocatePages(int pages){
  void* res = mmap(0, pages * GetPageSize(), PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE, -1, 0);
  Assert(res != MAP_FAILED);
 
  pagesAllocated += pages;
  return res;
}

void DeallocatePages(void* ptr,int pages){
  pagesDeallocated += pages;
  munmap(ptr,pages * GetPageSize());
}

long PagesAvailable(){
  long res = get_avphys_pages(); // No idea how good this is, appears to "kinda" work after large allocations (and writing to the pages).
  return res;
}

void AlignArena(Arena* arena,int alignment){
  int offset = arena->used % alignment;

  if(offset == 0){
    return;
  } else {
    PushBytes(arena,alignment - offset);
  }
}

Arena InitArena_(size_t size,const char* file,int line){
  Arena arena = {};

  arena.used = 0;
  arena.totalAllocated = size;
  arena.mem = (Byte*) calloc(size,sizeof(Byte));
  arena.fileCreationPlace = file;
  arena.lineCreationPlace = line;

  if(arena.mem == nullptr){
    fprintf(stderr,"Error allocating memory. Make sure enough memory is available\n");
    exit(1);
  }

  Assert(IS_ALIGNED_64(arena.mem));

  ASAN_POISON_MEMORY_REGION(arena.mem,arena.totalAllocated);
  
  return arena;
}

Arena SubArena(Arena* arena,size_t size){
  AlignArena(arena,alignof(void*));
  Byte* mem = PushBytes(arena,size);

  Arena res = {};
  res.mem = mem;
  res.totalAllocated = size;

  return res;
}

void Reset(Arena* arena){
  arena->used = 0;

  ASAN_POISON_MEMORY_REGION(arena->mem,arena->totalAllocated);
}

void Free(Arena* arena){
  ASAN_UNPOISON_MEMORY_REGION(arena->mem,arena->totalAllocated);

  free(arena->mem);
  arena->totalAllocated = 0;
  arena->used = 0;
}

size_t MemoryUsage(Arena* arena){
  return arena->used;
}

ArenaMark MarkArena(Arena* arena){
  ArenaMark mark = {};
  mark.arena = arena;
  mark.mark = &arena->mem[arena->used];
  return mark;
}

void PopMark(ArenaMark mark){
  Arena* arena = mark.arena;

  int biggerUsed = arena->used;
  arena->used = mark.mark - arena->mem;
  
  ASAN_POISON_MEMORY_REGION(&arena->mem[arena->used],biggerUsed - arena->used);
}

Byte* PushBytes(Arena* arena, size_t size){
  Byte* ptr = &arena->mem[arena->used];

  if(arena->used + size > arena->totalAllocated){
    printf("[%s] Used: %zd, Size: %zd, Total: %zd\n",__PRETTY_FUNCTION__,arena->used,size,arena->totalAllocated);
    NOT_IMPLEMENTED("Need to change arena to linked list approach");
    exit(0);
  }
  
  arena->used += size;
  arena->maximum = MAX(arena->maximum,arena->used);

  ASAN_UNPOISON_MEMORY_REGION(ptr,size);
  
  return ptr;
}

size_t SpaceAvailable(Arena* arena){
  size_t remaining = arena->totalAllocated - arena->used;
  return remaining;
}

StringBuilder* StartString(Arena* out){
  StringBuilder* builder = PushStruct<StringBuilder>(out);
  builder->arena = out;

  // Simpler to preallocate one node, very rare for a StringBuilder to be started and not used once
  builder->head = PushStruct<StringNode>(out);
  builder->tail = builder->head;
  
  return builder;
}

void StringBuilder::PushString(String string){
  StringNode* ptr = this->tail;

  if(debugPrint){
    printf("%.*s",UN(string));
  }
  
  String str = string;
  while(1){
    i16 toCopyAmount = MIN((long unsigned) str.size,(STRING_NODE_SIZE - ptr->used));
    memcpy(&ptr->buffer[ptr->used],str.data,toCopyAmount);

    str.data += toCopyAmount;
    str.size -= toCopyAmount;
    ptr->used += toCopyAmount;
    
    if(ptr->used == STRING_NODE_SIZE){
      ptr->next = PushStruct<StringNode>(arena);
      ptr = ptr->next;
    }

    if(str.size == 0){
      break;
    }
  }

  this->tail = ptr;
}

// TODO: Performance will drop if this gets called repeatedly and in contexts where we are constantly pushing chars
//       Need to start tracking that sort of stuff in debug mode.
void StringBuilder::PushChar(char ch){
  String str = {};
  str.data = &ch;
  str.size = 1;
  PushString(str);
}

void StringBuilder::vPushString(const char* format,va_list args){
  TEMP_REGION(temp,arena);
  String toPush = ::vPushString(temp,format,args);
  PushString(toPush);
}

char StringBuilder::GetLastCharacterOrElse(char other){
  StringNode* ptr = this->tail;

  if(ptr && ptr->used > 0){
    return ptr->buffer[ptr->used - 1];
  }

  return other;
}

void StringBuilder::PushSpaces(int amount){
  for(int i = 0; i < amount; i++){
    this->PushChar(' ');
  }
}

void StringBuilder::PushString(const char* format,...){
  va_list args;
  va_start(args,format);

  vPushString(format,args);

  va_end(args);
}

String PushString(Arena* out,StringBuilder* builder){
  int totalSize = 0;
  for(StringNode* ptr = builder->head; ptr != nullptr; ptr = ptr->next){
    totalSize += ptr->used;
  }

  Byte* data = PushBytes(out,totalSize + 1); // Null byte appended

  String res = {};
  res.data = (const char*) data;
  res.size = totalSize;
  
  for(StringNode* ptr = builder->head; ptr != nullptr; ptr = ptr->next){
    memcpy(data,ptr->buffer,ptr->used);
    data += ptr->used;
  }

  *data = '\0';
  
  return res;
}

bool Empty(StringBuilder* b){
  bool res = (b->head->used == 0);
  return res;
}

String PushString(Arena* arena,String ss){
  int size = ss.size;
  
  Byte* mem = PushBytes(arena,size + 1);

  String res = {};
  res.data = (const char*) mem;
  res.size = size;

  memcpy((void*) res.data,ss.data,ss.size);
  mem[size] = '\0';

  return res;
}

String vPushString(Arena* arena,const char* format,va_list args){
  va_list copy;
  va_copy(copy,args);

  int extraBuffer; // Just to make sure that vsnprintf with 0 size does not cause problems with a nullptr we pass it just a bit of memory.
  int stringSizeWithTerm = vsnprintf((char*) &extraBuffer,0,format,copy);
  char* buffer = (char*) PushBytes(arena,stringSizeWithTerm + 1);

  int size = vsnprintf(buffer,stringSizeWithTerm + 1,format,args);

  Assert(size == stringSizeWithTerm);

  String res = String(buffer,size);

  return res;
}

String PushString(Arena* arena,const char* format,...){
  va_list args;
  va_start(args,format);

  String res = vPushString(arena,format,args);

  va_end(args);

  return res;
}

bool BitIterator::operator!=(BitIterator& iter){ // Returns false if passed over iter
   bool passedOver = currentByte > iter.currentByte || (currentByte == iter.currentByte && currentBit >= iter.currentBit);

   return !passedOver;
}

void BitIterator::operator++(){
  int byteSize = (array->bitSize + 7) / 8;

  // Increment once
  currentBit += 1;
  if(currentBit >= 8){
    currentBit = 0;
    currentByte += 1;
  }

  // Stop at first valid found after
  // TODO: Maybe use the FirstBitSetIndex function, instead of this
  //       Need to change that function to maybe return bitSize if not
  while(currentByte < byteSize){
    unsigned char ch = array->memory[currentByte];

    if(!ch){
      currentByte += 1;
      currentBit = 0;
      continue;
    }

    // Fallthrough switch
    switch(currentBit){
    case 0: if(ch & 0x01) goto end; else ++currentBit;
    case 1: if(ch & 0x02) goto end; else ++currentBit;
    case 2: if(ch & 0x04) goto end; else ++currentBit;
    case 3: if(ch & 0x08) goto end; else ++currentBit;
    case 4: if(ch & 0x10) goto end; else ++currentBit;
    case 5: if(ch & 0x20) goto end; else ++currentBit;
    case 6: if(ch & 0x40) goto end; else ++currentBit;
    case 7: if(ch & 0x80) goto end; else {
      currentBit = 0;
      currentByte += 1;
    }
    }
  }

 end:

  //Assert(array->Get(*(*this)));
  return;
}

int BitIterator::operator*(){
  int index = currentByte * 8 + currentBit;
  return index;
}

void BitArray::Init(Byte* memory,int bitSize){
  this->memory = memory;
  this->bitSize = bitSize;
  this->byteSize = BitSizeToByteSize(bitSize);
  Assert(IS_ALIGNED_32(this->byteSize));
}

void BitArray::Init(Arena* arena,int bitSize){
  this->memory = MarkArena(arena).mark;
  this->bitSize = bitSize;
  this->byteSize = ALIGN_UP_32(BitSizeToByteSize(bitSize));
  PushBytes(arena,this->byteSize); // Makes it easier to use popcount
}

void BitArray::Fill(bool value){
  int fillValue = (value ? 0xff : 0x00);

  for(int i = 0; i < this->byteSize; i++){
    this->memory[i] = fillValue;
  }
}

void BitArray::Copy(BitArray array){
  Assert(this->bitSize >= array.bitSize);

  Memcpy(this->memory,array.memory,byteSize);
}

int BitArray::Get(int index){
  Assert(index < this->bitSize);

  int byteIndex = index / 8;
  int bitIndex = index % 8;
  Byte byte = memory[byteIndex];
  int result = (byte & (1 << bitIndex) ? 1 : 0);

  return result;
}

void BitArray::Set(int index,bool value){
  Assert(index >= 0 && index < this->bitSize);

  int byteIndex = index / 8;
  int bitIndex = index % 8;

  if(value){
    memory[byteIndex] |= (1 << bitIndex);
  } else {
    memory[byteIndex] &= ~(1 << bitIndex);
  }
}

int BitArray::GetNumberBitsSet(){
  int count = 0;

#if 1
  i32* ptr = (i32*) this->memory;
  int i = 0;
  for(;i < this->bitSize; i += 32){
    count += PopCount(*ptr);
    ptr += 1;
  }
#else
  // Deal with data not aligned to 4
  int32* ptr = (int32*) this->memory;
  int i = 0;
  for(;(i + 32) < this->bitSize; i += 32){
    count += PopCount(*ptr);
    ptr += 1;
  }

  if(i < this->bitSize){
    int bytes = BitSizeToByteSize(this->bitSize - i);

    int32 test = {};
    int8* testView = &test;
    int8* ptrView = (int8*) ptr;

    switch(bytes){
    case 1: testView[0] = ptrView[0];
    case 2: testView[1] = ptrView[1];
    case 3: testView[2] = ptrView[2];
    case 4: testView[3] = ptrView[3]; // Shouldn't happen, as it means we are aligned
    }

    count += PopCount(test);
  }
#endif

  return count;
}

int BitArray::FirstBitSetIndex(){
#ifdef VERSAT_DEBUG
  int correct = 0;
  for(int i = 0; i < this->bitSize; i++){
    if(Get(i)){
      correct = i;
      break;
    }
  }
#endif
   
  u32* ptr = (u32*) this->memory;
  int i = 0;
  for(;i < this->bitSize; i += 32){
    if(*ptr != 0){
      int index = i + TrailingZerosCount(*ptr);
#ifdef VERSAT_DEBUG
      Assert(index == correct);
#endif
      return index;
    }
    ptr += 1;
  }
  Assert(false); // Not correct but good for the current needs
  return -1;
}

int BitArray::FirstBitSetIndex(int start){
  // TODO: For now I want correctness, find the bug to trailing zero.
  //#ifdef VERSAT_DEBUG
  int correct = -1;
  for(int i = start; i < this->bitSize; i++){
    if(Get(i)){
      correct = i;
      break;
    }
  }
  
  return correct;
//#endif

  Assert(start < this->bitSize);
  int i = ALIGN_UP_32(start - 31);
  u32 startDWord = BitSizeToDWordSize(i);
  u32* ptr = (u32*) this->memory;
  ptr = &ptr[startDWord];

  u32 val = *ptr;

  while(val != 0){
    int bitIndex = TrailingZerosCount(val);
    int index = i + bitIndex;
    if(index >= this->bitSize){
      Assert(false); // Not correct but good for the current needs
      return -1;
    }
    if(index >= start){
#ifdef VERSAT_DEBUG
      Assert(index == correct);
#endif
      return index;
    }

    val = CLEAR_BIT(val,bitIndex);
  }

  i += 32;
  ptr += 1;
  for(;i < this->bitSize; i += 32){
    if(*ptr != 0){
      int index = i + TrailingZerosCount(*ptr);
#ifdef VERSAT_DEBUG
      Assert(index == correct);
#endif
      return index;
    }
    ptr += 1;
  }
  Assert(false); // Not correct but good for the current needs
  return -1;
}

void BitArray::operator&=(BitArray& other){
  Assert(this->bitSize == other.bitSize);

  for(int i = 0; i < byteSize; i++){
    this->memory[i] &= other.memory[i];
  }
}

BitIterator BitArray::begin(){
  BitIterator iter = {};
  iter.array = this;

  if(bitSize == 0){
    return iter;
  }

  if(!Get(0)){
    ++iter;
  }

  return iter;
}

BitIterator BitArray::end(){
  BitIterator iter = {};
  iter.array = this;
  iter.currentByte = bitSize/ 8;
  iter.currentBit = bitSize % 8;
  return iter;
}

String Repr(BitArray in,Arena* out){
  int size = in.bitSize;
  char* bytes = (char*) PushBytes(out,size);
  for(int i = 0; i < size; i++){
    bytes[i] = in.Get(i) ? '1' : '0';
  }
  String res = String(bytes,size);
  return res;
}

// End of memory 


// Start of utilsCore

String Cut(String base,int fromStart,int fromEnd){
  String in = base;
  
  in.size -= fromStart + fromEnd;
  in.data += fromStart;

  if(in.size <= 0){
    return {};
  }
  return in;
}

String SubString(String base,int size){
  String in = base;
  in.size = size;
  return in;
}

char* StaticFormat(const char* format,...){
  static const int BUFFER_SIZE = 1024*4;
  static char buffer[BUFFER_SIZE];
  static char buffer2[BUFFER_SIZE];
  static char buffer3[BUFFER_SIZE];
  static char buffer4[BUFFER_SIZE];
  static int currentBuffer = 0;
  
  va_list args;
  va_start(args,format);
  int written;

  char* ptr = buffer;
  if(currentBuffer == 1){
    ptr = buffer2;
  }
  if(currentBuffer == 2){
    ptr = buffer3;
  }
  if(currentBuffer == 3){
    ptr = buffer4;
  }

  written = vsnprintf(ptr,BUFFER_SIZE,format,args);

  if(written == BUFFER_SIZE - 1){
    Assert(false); // NOTE: We are probably using StaticFormat in a situation where we shouldn't.
    exit(-1);
  }

  currentBuffer = (currentBuffer + 1) % 4;
    
  va_end(args);
  
  return ptr;
}

void ReportNotImplemented(String msg){
  // TODO: We might want to make this a bit prettier since this is user side stuff
  printf("%.*s",UN(msg));
}

Time GetTime(){
  timespec time;
  clock_gettime(CLOCK_MONOTONIC, &time);

  Time t = {};
  t.seconds = time.tv_sec;
  t.microSeconds = time.tv_nsec / 1000;

  return t;
}

// Misc
const char* GetFilename(const char* fullpath){
  const char* lastGood = fullpath;
  const char* ptr = fullpath;

  while(*ptr != '\0'){
    if(*ptr == '/'){
      lastGood = ptr + 1;
    }
    ptr += 1;
  }

  return lastGood;
}

void FlushStdout(){
  fflush(stdout);
}

static char* GetNumberRepr(u64 number){
  static char buffer[32];

  if(number == 0){
    buffer[0] = '0';
    buffer[1] = '\0';
    return buffer;
  }

  u64 val = number;
  buffer[31] = '\0';
  int index = 30;
  while(val){
    buffer[index] = '0' + (val % 10);
    val /= 10;
    index -= 1;
  }

  return &buffer[index+1];
}

void PrintTime(Time time,const char* id){
  printf("[TimeIt] %15s: ",id);

  {
    int digits = NumberDigitsRepresentation(time.seconds);
    char* secondsRepr = GetNumberRepr(time.seconds);

    for(int i = 0; i < digits; i++){
      printf("%c",secondsRepr[i]);
    }
  }
  printf(".");
  {
    int digits = NumberDigitsRepresentation(time.microSeconds);
    char* nanoRepr = GetNumberRepr(time.microSeconds);

    for(int i = 0; i < (6 - digits); i++){
      printf("0");
    }

    for(int i = 0; i < digits; i++){
      printf("%c",nanoRepr[i]);
    }
  }

  Time temp = time;
  temp.seconds = SwapEndianess(time.seconds);
  temp.microSeconds = SwapEndianess(time.microSeconds);

  unsigned char* hexVal = GetHexadecimal((const unsigned char*) &temp,sizeof(Time)); // Helper function to display result
  printf(" %s ",hexVal);

  printf("\n");
}

void TimeIt::Output(){
  // Cannot use floating point because of embedded
  Time end = GetTime();

  Time diff = {};
  diff.seconds = end.seconds - start.seconds;
  diff.microSeconds = end.microSeconds - start.microSeconds;

  Assert(end > start);

  PrintTime(diff,id);
}

Time operator-(const Time& s1,const Time& s2){
  Time res = {};

  Assert(s1 > s2 || s1 == s2);

  int S1 = s1.seconds;
  int S2 = s2.seconds;
  int M1 = s1.microSeconds;
  int M2 = s2.microSeconds;
  
  while(M1 < M2){
    M1 += 1000000;
    S1 -= 1;
  }

  Assert(S1 >= S2);
  
  res.seconds = S1 - S2;
  res.microSeconds = M1 - M2;
  
  return res;
}

Time operator+(const Time& s1,const Time& s2){
  Time res = {};
  
  res.seconds = s1.seconds + s2.seconds;
  res.microSeconds = s1.microSeconds + s2.microSeconds;

  if(res.microSeconds > 1000000){
    res.seconds += res.microSeconds / 1000000;
    res.microSeconds %= res.microSeconds;
  }
  
  return res;
}

bool operator>(const Time& s1,const Time& s2){
  bool res = (s1.seconds == s2.seconds ? s1.microSeconds > s2.microSeconds : s1.seconds > s2.seconds);
  return res;
}

bool operator==(const Time& s1,const Time& s2){
  bool res = (s1.seconds == s2.seconds && s1.microSeconds == s2.microSeconds);
  return res;
}

// Misc
int RoundUpDiv(int dividend,int divisor){
  int div = dividend / divisor;

  if(dividend % divisor == 0){
    return div;
  } else {
    return (div + 1);
  }
}

int log2i(int value){
  int res = 0;

  value -= 1; // If value matches a power of 2, we still want to return the previous value

  // Any weird bug check this first
  if(value <= 0)
    return 0;

  while(value > 1){
    value /= 2;
    res++;
  }

  res += 1;

  return res;
}

int AlignNextPower2(int val){
  if(val <= 0){
    return 0;
  }

  int res = 1;
  while(res < val){
    res *= 2;
  }

  return res;
}

int Align(int val,int alignment){
  Assert(alignment != 0);
  int remainder = val % alignment;
  if(remainder == 0){
    return val;
  }

  int res = val + (alignment - remainder);
  return res;
}

unsigned int AlignBitBoundary(unsigned int val,int numberBits){ // Align value so the lower numberBits are all zeros
  if(numberBits == 0){
    return val;
  }

  Assert(((size_t) numberBits) < sizeof(val) * 8);

  unsigned int lowerVal = MASK_VALUE(val,numberBits);
  if(lowerVal == 0){
    return val;
  }

  unsigned int lowerRemoved = val & ~FULL_MASK(numberBits);
  unsigned int res = lowerRemoved + BIT_MASK(numberBits);

  return res;
}

bool IsPowerOf2(int val){
  bool res = (val != 0) && ((val & (val - 1)) == 0);
  return res;
}

int RandomNumberBetween(int minimum,int maximum){
  int randomValue = GetRandomNumber();
  int delta = maximum - minimum;

  if(delta <= 0){
    return minimum;
  }

  int res = minimum + Abs(randomValue % delta);
  return res;
}

int Clamp(int min,int val,int max){
  if(val < min){
    return min;
  }
  if(val >= max){
    return max;
  }

  return val;
}

float Sqrt(float n){
  float high = 1.8446734e+19;
  float low = 0.0f;

  float middle;
  for(int i = 0; i < 256; i++){
    middle = (high / 2.0f) + (low / 2.0f); // Divide individually otherwise risk of overflowing the addition

    float squared = middle * middle;

    if(FloatEqual(squared,n)){
      break;
    } else if(squared > n){
      high = middle;
    } else {
      low = middle;
    }
  }

  return middle;
}

float Abs(float val){
  float res = val;
  if(val < 0.0f){
    res = -val;
  }
  return res;
}

double Abs(double val){
  double res = val;
  if(val < 0.0){
    res = -val;
  }
  return res;
}

int Abs(int val){
  int res = val;
  if(val < 0){
    res = -val;
  }
  return res;
}

int Abs(unsigned int val){
  int conv = (int) val;
  int res = Abs(conv);
  return res;
}

bool FloatEqual(float f0,float f1,float epsilon){
  if(f0 == f1){
    return true;
  }

  float norm = Abs(f0) + Abs(f1);
  norm = std::min(norm,std::numeric_limits<float>::max());
  float diff = Abs(f0 - f1);

  bool equal = diff < norm * epsilon;

  return equal;
}

bool FloatEqual(double f0,double f1,double epsilon){
  if(f0 == f1){
    return true;
  }

  float norm = Abs(f0) + Abs(f1);
  norm = std::min(norm,std::numeric_limits<float>::max());
  float diff = Abs(f0 - f1);

  bool equal = diff < norm * epsilon;

  return equal;
}

int SwapEndianess(int val){
  unsigned char* view = (unsigned char*) &val;

  int res = (view[0] << 24) |
            (view[1] << 16) |
            (view[2] << 8)  |
            (view[3]);

  return res;
}

u64 SwapEndianess(u64 val){
  unsigned char* view = (unsigned char*) &val;

  u64 res = ((u64) view[0] << 56) |
             ((u64) view[1] << 48) |
             ((u64) view[2] << 40) |
             ((u64) view[3] << 32) |
             ((u64) view[4] << 24) |
             ((u64) view[5] << 16) |
             ((u64) view[6] << 8)  |
             ((u64) view[7]);

  return res;
}

int NumberDigitsRepresentation(i64 number){
  int nDigits = 0;

  if(number == 0){
    return 1;
  }

  i64 num = number;
  if(num < 0){
    nDigits += 1; // minus sign
    num *= -1;
  }

  while(num > 0){
    num /= 10;
    nDigits += 1;
  }

  return nDigits;
}

static unsigned int randomSeed = 1;
void SeedRandomNumber(unsigned int val){
  if(val == 0){
    randomSeed = 1;
  } else {
    randomSeed = val;
  }
}

unsigned int GetRandomNumber(){
  // Xorshift
  randomSeed ^= randomSeed << 13;
  randomSeed ^= randomSeed >> 17;
  randomSeed ^= randomSeed << 5;
  return randomSeed;
}

bool CompareString(String str1,String str2){
  if(str1.size != str2.size){
    return false;
  }

  bool res = (memcmp(str1.data,str2.data,str1.size) == 0);

  return res;
}

bool Empty(String str){
  return (str.data == 0 || str.size == 0);
}

int CompareStringOrdered(String str1,String str2){
  int minSize = std::min(str1.size,str2.size);
  for(int i = 0; i < minSize; i++){
    if(str1[i] == str2[i]){
      continue;
    }

    return (str2[i] - str1[i]);
  }

  if(str1.size == str2.size){
    return 0;
  } else {
    return (str2.size - str1.size);
  }
}

char GetHexadecimalChar(int value){
  if(value < 10){
    return '0' + value;
  } else{
    return 'a' + (value - 10);
  }
}

unsigned char* GetHexadecimal(const unsigned char* text, int str_size){
  static unsigned char buffer[2048+1];
  int i;

  for(i = 0; i< str_size; i++){
    Assert(i * 2 < 2048);

    int ch = (int) ((unsigned char) text[i]);

    buffer[i*2] = GetHexadecimalChar(ch / 16);
    buffer[i*2+1] = GetHexadecimalChar(ch % 16);
  }

  buffer[(i)*2] = '\0';

  return buffer;
}

// The following two functions together will error if not decimal or hexadecimal
static int CharToInt(char ch){
  if(ch >= '0' && ch <= '9'){
    return ch - '0';
  } else if(ch >= 'A' && ch <= 'F'){
    return 10 + (ch - 'A');
  } else if(ch >= 'a' && ch <= 'f'){
    return 10 + (ch - 'a');
  } else {
    NOT_POSSIBLE("Assuming that function is only called in places where we know char must be hex");
  }
  return 0;
}

bool Contains(String bigger,String smaller){
  TEMP_REGION(temp,nullptr);
  
  String withNull = PushString(temp,bigger);
  
  void* ptr = (void*) strstr(withNull.data,StaticFormat("%.*s",UN(smaller)));
  bool res = (ptr != nullptr);
  
  return res;
}

int ParseInt(String ss){
  const char* str = ss.data;
  int size = ss.size;

  int sign = 1;
  if(size >= 1 && str[0] == '-'){
    sign = -1;
    size -= 1;
    str += 1;
  }

  if(size >= 2 && str[0] == '0' && (str[1] == 'x' || str[1] == 'X')){ // Hexadecimal
      int res = 0;

      for(int i = 2; i < size; i++){
        res *= 16;
        res += CharToInt(str[i]);
      }

      return (res * sign);
  } else {
    int res = 0;
    for(int i = 0; i < size; i++){
      Assert(str[i] >= '0' && str[i] <= '9');

      res *= 10;
      res += CharToInt(str[i]);
    }
    return (res * sign);
  }
}

bool IsNumber(String str){
  bool res = true;
  for(char ch : str){
    if(!(ch >= '0' && ch <= '9')){
      res = false;
    }
  }
  return res;
}

// End of utilsCore













String TrimWhitespaces(String in){
  if(in.data == nullptr || in.size == 0){
    return in;
  }
  
  const char* start = in.data;
  const char* end = &in.data[in.size-1];

  while(std::isspace(*start) && start < end) ++start;
  while(std::isspace(*end) && end > start) --end;

  String res = {};
  res.data = start;
  res.size = end - start + 1;

  return res;
}

static Array<String> SplitPath(String path,Arena* out){
  Array<String> res = Split(path,'/',out);
  for(String& s : res){
    s = TrimWhitespaces(s);
  }
  return res;
}

String GetCommonPath(String path1,String path2,Arena* out){
  TEMP_REGION(temp,out);

  // TODO: This function is currently kinda hardcoded to expect both inputs to start in the same folder.
  //       This is also important for the return path, because I want the result of this function to start in the same folder.
  //       If paths differ on their beginning we could fix this function by first finding the absolute path of each and start from there, but at that point I would need to see what would we do about the format of the result for that case
  
  Array<String> split1 = SplitPath(path1,temp);
  Array<String> split2 = SplitPath(path2,temp);

  auto builder = StartString(temp);
  for(int i = 0; i < MIN(split1.size,split2.size); i++){
    if(i != 0){
      builder->PushString("/");
    }
    if(CompareString(split1[i],split2[i])){
      builder->PushString(split1[i]);
    }
  }

  return PushString(out,builder);
}

String PushEscapedString(Arena* out,String toEscape,char spaceSubstitute){
  TEMP_REGION(temp,out);

  auto builder = StartString(out);

  for(int i = 0; i < toEscape.size; i++){
    switch(toEscape[i]){
    case '\a': builder->PushString("\\a"); break;
    case '\b': builder->PushString("\\b"); break;
    case '\r': builder->PushString("\\r"); break;
    case '\f': builder->PushString("\\f"); break;
    case '\t': builder->PushString("\\t"); break;
    case '\n': builder->PushString("\\n"); break;
    case '\0': builder->PushString("\\0"); break;
    case '\v': builder->PushString("\\v"); break;
    case ' ': builder->PushChar(spaceSubstitute); break;
    default:  builder->PushChar(toEscape[i]); break;
    }
  }

  String res = PushString(out,builder);
  return res;
}

void PrintEscapedString(String toEscape,char spaceSubstitute){
  for(int i = 0; i < toEscape.size; i++){
    switch(toEscape[i]){
    case '\a': puts("\\a"); break;
    case '\b': puts("\\b"); break;
    case '\r': puts("\\r"); break;
    case '\f': puts("\\f"); break;
    case '\t': puts("\\t"); break;
    case '\n': puts("\\n"); break;
    case '\0': puts("\\0"); break;
    case '\v': puts("\\v"); break;
    case ' ':  printf("%c",spaceSubstitute); break;
    default:   printf("%c",toEscape[i]); break;
    }
  }
}

String ReprMemorySize(size_t val,Arena* out){
  if(val < 1024){
    return PushString(out,"%d bytes",(int) val);
  } else if(val < Megabyte(1)){
    int leftover = val % 1024;
    return PushString(out,"%d.%.3d kilobytes",(int) (val / 1024),leftover);
  } else if(val < Gigabyte(1)){
    int leftover = val % (1024 * 1024);
    return PushString(out,"%d.%.3d megabytes",(int) (val / (1024 * 1024)),leftover);
  } else {
    int leftover = val % (1024 * 1024 * 1024);
    return PushString(out,"%d.%.3d gigabytes",(int) (val / (1024 * 1024 * 1024)),leftover);
  }
  NOT_IMPLEMENTED("");
  return {};
}

String JoinStrings(Array<String> strings,String separator,Arena* out){
  TEMP_REGION(temp,out);
  bool first = true;
  auto builder = StartString(temp);
  for(String str : strings){
    if(first){
      first = false;
    } else {
      builder->PushString(separator);
    }

    builder->PushString(str);
  }

  return PushString(out,builder);
}

String PushBinaryRepr(Arena* out,int number){
  char* buffer = (char*) PushBytes(out,33);
  int index = 0;
  for(int i = 31; i >= 0; i--){
    buffer[index++] = (number & (1 << i)) ? '1' : '0';
  }

  buffer[32] = '0';
  String res = {};
  res.data = buffer;
  res.size = 32;

  return res;
}

String JoinStrings(ArenaList<String>* strings,String separator,Arena* out){
  TEMP_REGION(temp,out);
  bool first = true;
  auto builder = StartString(temp);
  for(String str : strings){
    if(first){
      first = false;
    } else {
      builder->PushString(separator);
    }

    builder->PushString(str);
  }

  return PushString(out,builder);
}

Array<String> Split(String content,char sep,Arena* out){
  TEMP_REGION(temp,out);
  int index = 0;
  int size = content.size;

  auto list = PushList<String>(temp);
  
  while(1){
    int start = index;
    while(index < size && content[index] != sep){
      index += 1;
    }
    int end = index; // content[end] is either sep or last character.
    
    String line = {};
    if(start >= size){
      break;
    } else if(index >= size){
      line = {&content[start],end - start};
      *list->PushElem() = line;
      break;
    } else if(content[index] == sep){
      line = {&content[start],end - start};
    } else {
      line = {&content[start],end - start + 1};
      //Assert(false);
    }

    *list->PushElem() = line;

    index += 1;
  }
  
  Array<String> res = PushArray(out,list);
  return res;
}

Array<int> PushArrayRange(int start,int end,Arena* out){
  Array<int> res = PushArray<int>(out,end - start);
  int index = 0;
  for(int i = start; i < end; i++){
    res[index++] = i;
  }

  return res;
}

// ======================================
// BitArray

BitArray BitArray_From_BinaryString(String in,Arena* out){
  BitArray res = {};
  res.Init(out,in.size);

  for(int i = 0; i < in.size; i++){
    char v = in[in.size - 1 - i];
    res.Set(i,v == '1');
  }
  return res;
}

// ======================================
// Base64

const char base64Table[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

unsigned Base64Value_From_Char(char ch){
#ifdef BR
#error "BR macro is not free to use, we need to simplify logic"
#endif
#define BR(CH,VAL) case CH: res = VAL; break;

  unsigned res = 0;
  switch(ch){
  BR('A', 0) BR('Q',16) BR('g',32) BR('w',48) 
  BR('B', 1) BR('R',17) BR('h',33) BR('x',49)
  BR('C', 2) BR('S',18) BR('i',34) BR('y',50)
  BR('D', 3) BR('T',19) BR('j',35) BR('z',51)
  BR('E', 4) BR('U',20) BR('k',36) BR('0',52)
  BR('F', 5) BR('V',21) BR('l',37) BR('1',53)
  BR('G', 6) BR('W',22) BR('m',38) BR('2',54)
  BR('H', 7) BR('X',23) BR('n',39) BR('3',55)
  BR('I', 8) BR('Y',24) BR('o',40) BR('4',56)
  BR('J', 9) BR('Z',25) BR('p',41) BR('5',57)
  BR('K',10) BR('a',26) BR('q',42) BR('6',58)
  BR('L',11) BR('b',27) BR('r',43) BR('7',59)
  BR('M',12) BR('c',28) BR('s',44) BR('8',60)
  BR('N',13) BR('d',29) BR('t',45) BR('9',61)
  BR('O',14) BR('e',30) BR('u',46) BR('+',62)
  BR('P',15) BR('f',31) BR('v',47) BR('/',63)
  default: Assert(false);
  }
#undef BR
  return res;
}

String Base64_From_BitArray(BitArray in,Arena* out){
  int bitSize = in.bitSize;
  int bitSizeAligned = ((bitSize + 7) / 8) * 8;
  int byteSize = (bitSize + 7) / 8;

  int base64Size = (((byteSize + 2) / 3) * 4);
  
  char* buffer = (char*) PushBytes(out,sizeof(char) * base64Size);

  int bufferIndex = 0;

  int index = 0;
  while(index < bitSizeAligned){
    unsigned baseValue = 0;
    for(int i = 5; i >= 0 && index < bitSizeAligned; i--){
      int bit = 0;
      if(index < bitSize){
        bit = in.Get(index);
      }

      if(bit){
        baseValue |= (1 << i);
      }

      index += 1;
    }

    Assert(baseValue < 64);
    buffer[bufferIndex++] = base64Table[baseValue];
  }

  while(bufferIndex < base64Size){
    buffer[bufferIndex++] = '=';
  }

  String res = String(buffer,base64Size);
  return res;
}

BitArray BitArray_From_Base64(String in,int bitsize,Arena* out){
  BitArray res = {};
  res.Init(out,bitsize);

  int inIndex = 0;
  for(int index = 0; index < bitsize; index++){
    unsigned val = Base64Value_From_Char(in[index / 6]);
    int bitIndex = 5 - (index % 6);
    unsigned bit = (val & (1 << bitIndex));

    res.Set(index,bit);
  }

  return res;
}

bool DIM_IsValid(Array<int> indexes,Array<int> end){
  if(indexes.size == 0 || end.size == 0){
    return false;
  }
  if(indexes[0] >= end[0]){
    return false;
  }

  return true;
}

bool DIM_IncrementInPlace(Array<int> indexes,Array<int> start,Array<int> end){
  if(indexes.size == 0){
    return false;
  }
  
  Assert(indexes.size == end.size);

  if(indexes[0] >= end[0]){
    return false;
  }

  int size = indexes.size;

  for(int i = size - 1; i >= 0; i--){
    indexes[i] += 1;

    if(i != 0 && indexes[i] >= end[i]){
      int val = 0;
      if(i < start.size){
        val = start[i];
      }

      indexes[i] = val;
      continue;
    }

    return true;
  }

  return false;
}
