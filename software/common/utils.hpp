#pragma once

#include <cstdlib>
#include <cstdio>
#include <string.h>
#include <stdint.h>
#include "assert.h"

#include <initializer_list>
#include <errno.h>

template<typename T> using BracketList = std::initializer_list<T>;

#if defined(__SANITIZE_ADDRESS__)
#include <sanitizer/asan_interface.h>
#define ASAN_POISON_MEMORY_REGION(addr, size) \
  __asan_poison_memory_region((addr), (size))
#define ASAN_UNPOISON_MEMORY_REGION(addr, size) \
  __asan_unpoison_memory_region((addr), (size))
#else
#define ASAN_POISON_MEMORY_REGION(addr, size) \
  ((void)(addr), (void)(size))
#define ASAN_UNPOISON_MEMORY_REGION(addr, size) \
  ((void)(addr), (void)(size))
#endif 

// ======================================
// Compile time

#define CI(x) (x - '0')
#define TWO_DIGIT(x,y) (CI(x) * 10 + CI(y))
#define COMPILE_TIME (TWO_DIGIT(__TIME__[0],__TIME__[1]) * 3600 + TWO_DIGIT(__TIME__[3],__TIME__[4]) * 60 + TWO_DIGIT(__TIME__[6],__TIME__[7]))

// ======================================
// Basic language utilities

#define ALWAYS_INLINE __attribute__((always_inline)) inline
#define UNUSED __attribute__((unused))
#define WARN_UNUSED __attribute__((warn_unused_result))
#define readonly //UNUSED __attribute__((section(".data.rel.ro")))

#undef  ARRAY_SIZE
#define ARRAY_SIZE(array) ((int) (sizeof(array) / sizeof(array[0])))

#define NUMBER_ARGS_(T1,T2,T3,T4,T5,T6,T7,T8,T9,TA,TB,TC,TD,TE,TF,TG,TH,Arg, ...) Arg
#define NUMBER_ARGS(...) NUMBER_ARGS_(-1,##__VA_ARGS__,16,15,14,13,12,11,10,9,8,7,6,5,4,3,2,1,0)

#define MIN(A,B) ((A) < (B) ? (A) : (B))
#define MAX(A,B) ((A) > (B) ? (A) : (B))

#define SWAP(A,B) do { \
   auto TEMP = A; \
   A = B; \
   B = TEMP; \
   } while(0)

// NOTE: This macro instructs gcc to give an error for any switch that does not implement every case.
//       Always end the switch with the END_SWITCH macro to restore the proper diagnostic message (which is just a warning)
#define FULL_SWITCH(expr) \
  _Pragma("GCC diagnostic push") \
  _Pragma("GCC diagnostic error \"-Wswitch-enum\"") \
  switch(expr) \
  _Pragma("GCC diagnostic pop")

#define SWITCH(expr) \
  _Pragma("GCC diagnostic push") \
  _Pragma("GCC diagnostic ignored \"-Wswitch-enum\"") \
  switch(expr) \
  _Pragma("GCC diagnostic pop")

#define ALIGN_DOWN(val,size) (val & (~(size - 1)))

// Helper functions named after bitsize. If using byte size, use the X(val,size) functions
#define ALIGN_DOWN_16(val) (val & (~1))
#define ALIGN_DOWN_32(val) (val & (~3))
#define ALIGN_DOWN_64(val) (val & (~7))
#define ALIGN_DOWN_128(val) (val & (~15))
#define ALIGN_DOWN_256(val) (val & (~31))
#define ALIGN_DOWN_512(val) (val & (~63))

#define ALIGN_UP(val,size) (((val) + (size - 1)) & ~(size - 1))

#define ALIGN_UP_16(val) (((val) + 1) & ~1)
#define ALIGN_UP_32(val) (((val) + 3) & ~3)
#define ALIGN_UP_64(val) (((val) + 7) & ~7)
#define ALIGN_UP_128(val) (((val) + 15) & ~15)
#define ALIGN_UP_256(val) (((val) + 31) & ~31)
#define ALIGN_UP_512(val) (((val) + 63) & ~63)

#define IS_ALIGNED(val,size) ((((uptr) val) & (size-1)) == 0x0)

#define IS_ALIGNED_16(val) ((((uptr) val) & 1) == 0x0)
#define IS_ALIGNED_32(val) ((((uptr) val) & 3) == 0x0)
#define IS_ALIGNED_64(val) ((((uptr) val) & 7) == 0x0)
#define IS_ALIGNED_128(val) ((((uptr) val) & 15) == 0x0)
#define IS_ALIGNED_256(val) ((((uptr) val) & 31) == 0x0)
#define IS_ALIGNED_512(val) ((((uptr) val) & 63) == 0x0)

// ======================================
// Bit operations

#define BIT_MASK(BIT) (1 << (BIT))
#define GET_BIT(VAL,INDEX) (VAL & (BIT_MASK(INDEX)))
#define SET_BIT(VAL,INDEX) (VAL | (BIT_MASK(INDEX)))
#define CLEAR_BIT(VAL,INDEX) (VAL & ~(BIT_MASK(INDEX)))
#define COND_BIT_MASK(BIT,COND) (COND ? BIT_MASK(BIT) : 0)
#define FULL_MASK(BITS) (BIT_MASK(BITS) - 1)
#define MASK_VALUE(VAL,BITS) (VAL & FULL_MASK(BITS))

// ======================================
// Defer

template<typename F>
class _Defer{
public:
   F f;
   _Defer(F f) : f(f){};
   ~_Defer(){f();}
};

struct _DeferTag{};
template<typename F>
ALWAYS_INLINE _Defer<F> operator+(_DeferTag,F&& f){
   return _Defer<F>(f);
}

#define TEMP__defer(LINE) TEMPdefer_ ## LINE
#define TEMP_defer(LINE) TEMP__defer( LINE )
#define defer auto TEMP_defer(__LINE__) = _DeferTag() + [&]() // Only executes at the end of the code block

#define DEFER_CLOSE_FILE(NAME) defer{ \
  if(NAME){  \
    int res = fclose(NAME); \
    if(res){ \
      printf("Error closing file: %d\n",errno); \
    }\
    NAME = nullptr; \
  };\
}

// ======================================
// Once

struct _Once{};
struct _OnceTag{};
template<typename F>
ALWAYS_INLINE _Once operator+(_OnceTag,F&& f){
  f();
  return _Once{};
}

#define TEMP__once(LINE) __attribute__((unused)) TEMPonce_ ## LINE
#define TEMP_once(LINE) TEMP__once( LINE )
#define once static _Once TEMP_once(__LINE__) = _OnceTag() + [&] // Executes once even if called multiple times

// ======================================
// Test markers (test.py script picks up these and displays after tests end).
// When run the test script picks up on this and displays which tests executed this.
// Helpful to check which tests run a specific part of the code.

#define TEST_MARK() \
once(){ \
  printf("\n\nTEST_MARK_TO_BE_CAPTURED_BY_TEST_PY\n\n"); \
  ENTER_DEBUG(); \
}

#define TEST_MARK_VAL(C_STR) \
once(){ \
  printf("\n\nTEST_MARK_TO_BE_CAPTURED_BY_TEST_PY:%s\n\n",C_STR); \
  ENTER_DEBUG(); \
}

// nocheckin
extern bool currentlyDebugging;

// ======================================
// Assert and debug helpers

const char* GetFilename(const char* fullpath);
#define NEWLINE() do{ printf("\n"); fflush(stdout);} while(0)
#define LOCATION() do{ printf("%s:%d\n",GetFilename(__FILE__),__LINE__); fflush(stdout);} while(0)

#define Assert(EXPR) \
  do { \
    bool _ = !(EXPR);   \
if(_){ \
      NEWLINE(); \
      NEWLINE(); \
      NEWLINE(); \
      fprintf(stderr,"Assertion failed: %s\n",#EXPR); \
      fprintf(stderr,"At: "); LOCATION(); \
      fflush(stderr); \
      NEWLINE(); \
      NEWLINE(); \
      NEWLINE(); \
      __builtin_trap(); \
    } \
  } while(0)

// ======================================
// Inline debug markers

#define DEBUG_BREAK_IF(COND) do{ \
  if(currentlyDebugging) { \
    if(COND){ \
      fflush(stdout); \
      __asm__("int3"); \
      __asm__("nop");} \
  } else { \
    once{ \
      printf("Old debug break point still active:\n");  \
      LOCATION(); \
      printf("\n");  \
    }; \
  } \
  } while(0)

#define DEBUG_BREAK() DEBUG_BREAK_IF(true)

#define ENTER_DEBUG() if(currentlyDebugging) { \
  fflush(stdout); \
  __asm__("int3"); \
  __asm__("nop");} \

// TODO: Better name for this, or better ergonomics somewhat.
#define DEBUG_BREAK_OR_EXIT() \
  if(currentlyDebugging) { \
    DEBUG_BREAK(); \
  } else { \
    exit(-1); \
  }

// If possible use argument to put a simple string indicating the error that must likely occured
// We do not print it for now but useful for long lasting code.
#define NOT_IMPLEMENTED(...) do{ printf("%s:%d:1: error: Not implemented: %s",__FILE__,__LINE__,__PRETTY_FUNCTION__); fflush(stdout); Assert(false); } while(0) // Doesn't mean that something is necessarily future planned
#define NOT_POSSIBLE(...) do{DEBUG_BREAK(); __builtin_unreachable();} while(0)
#define UNHANDLED_ERROR(...) do{ fflush(stdout); Assert(false); } while(0) // Know it's an error, but only exit, for now
#define USER_ERROR(...) do{ fflush(stdout); exit(0); } while(0) // User error and program does not try to repair or keep going (report error before and exit)

#define C_STYLE_ENUM(NAME) \
inline NAME operator|(NAME lhs,NAME rhs){ \
  NAME res = (NAME) ((int) lhs | (int) rhs); \
  return res; \
} \
inline NAME& operator|=(NAME& lhs,NAME rhs){ \
  lhs = (NAME) ((int) lhs | (int) rhs); \
  return lhs; \
} \
inline NAME operator&(NAME lhs,NAME rhs){ \
  NAME res = (NAME) ((int) lhs & (int) rhs); \
  return res; \
} \
inline NAME& operator&=(NAME& lhs,NAME rhs){ \
  lhs = (NAME) ((int) lhs & (int) rhs); \
  return lhs; \
}

// ======================================
// Type abbreviations

typedef uint8_t Byte;
typedef uint8_t u8;
typedef int8_t i8;
typedef uint16_t u16;
typedef int16_t i16;
typedef uint32_t u32;
typedef int32_t i32;
typedef uint64_t u64;
typedef int64_t i64;
typedef intptr_t iptr;
typedef uintptr_t uptr;
typedef unsigned int uint;
typedef u32 b32;
typedef float f32;
typedef double f64;

// ======================================
// Numerical info

#ifndef INT_MAX
#define INT_MAX 2147483647
#endif

#ifndef INT_MIN
#define INT_MIN -2147483648
#endif

// ======================================
// Timer

struct Time{
   u64 microSeconds;
   u64 seconds;
};

Time GetTime();
void PrintTime(Time time,const char* id);
Time operator-(const Time& s1,const Time& s2);
Time operator+(const Time& s1,const Time& s2);
bool operator>(const Time& s1,const Time& s2);
bool operator==(const Time& s1,const Time& s2);
static constexpr Time Seconds(u64 seconds){Time t = {}; t.seconds = seconds; return t;};
static constexpr Time MilliSeconds(u64 milli){Time t = {}; t.microSeconds = milli * 1000; return t;};

// Automatically times a block in number of counts
class TimeIt{
public:
	Time start;
   const char* id;
   bool endedEarly;

   TimeIt(const char* id){this->id = id; start = GetTime(); endedEarly = false;};
   TimeIt(const char* id, bool activated){this->id = id; start = GetTime(); endedEarly = !activated;};
   ~TimeIt(){if(!endedEarly) Output();};
   void Output();
   void End(){Output(); endedEarly = true;}
   operator bool(){return true;}; // For the timeRegion trick
};
#define TIME_IT(ID) TimeIt timer_##__LINE__(ID)
#define TIME_IT_IF(ID,COND) TimeIt timer_##__LINE__(ID,COND)

#define __timeRegion(LINE) timeRegion_ ## LINE
#define _timeRegion(LINE) __timeRegion( LINE )
#define timeRegion(ID) if(TimeIt _timeRegion(__LINE__){ID})

#define timeRegionIf(ID,COND) if(TimeIt _timeRegion(__LINE__){ID,COND})

// ======================================
// Array 

template<typename T>
class ArrayIterator{
public:
   T* ptr;

   inline bool operator!=(const ArrayIterator<T>& iter){return ptr != iter.ptr;};
   inline ArrayIterator<T>& operator++(){++ptr; return *this;};
   inline T& operator*(){return *ptr;};
};

template<typename T> struct Array;

template<typename T>
struct Array{
  T* data;
  int size;

  Array() = default;

  inline T& operator[](int index) const {Assert(index >= 0);Assert(index < size); return data[index];}
  ArrayIterator<T> begin() const{return ArrayIterator<T>{data};};
  ArrayIterator<T> end() const{return ArrayIterator<T>{data + size};};
};

// ======================================
// String

static constexpr int MyStrLen(const char* str){
  int i = 0;
  while(str[i] != '\0') i++;
  return i;
}

class StringIterator{
public:
   const char* ptr;

   inline bool operator!=(const StringIterator& iter){return ptr != iter.ptr;};
   inline StringIterator& operator++(){++ptr; return *this;};
   inline const char& operator*(){return *ptr;};
};

struct String{
  const char* data;
  int size;

  String() = default;
  constexpr String(const char* in):data(in),size(MyStrLen(in)){};
  constexpr String(const char* in,int s):data(in),size(s){};

  inline const char& operator[](int index) const {Assert(index >= 0);Assert(index < size); return data[index];}
  StringIterator begin() const{return StringIterator{data};};
  StringIterator end() const{return StringIterator{data + size};};
};

#define C_ARRAY_TO_ARRAY(C_ARRAY) {C_ARRAY,sizeof(C_ARRAY) / sizeof(C_ARRAY[0])}

// Shorthand for UNPACK
#define UN(STR) (STR).size,(STR).data
#define UN_REVERSE(STR) (STR).data,(STR).size

template<typename First,typename Second>
struct Pair{
   union{
      First key;
      First first;
   };
   union{
      Second data;
      Second second;
   };
};

// Returns a statically allocated string, instead of implementing varg for everything
// Returned string uses statically allocated memory. Intended to be used to create quick small strings for other functions, instead of having to implement them as variadic. Can also be used to temporarely transform a String into a C-String
// Two calls to StaticFormat do not overwrite, but the third call will overwrite the result of the first one.
// NOTE: Extra care when using this function. Use it mainly to interface with C code style strings otherwise real risk of overwriting contents with other data

// TODO: I wonder if it would be better to have a arena backed region where we can dump strings and it acts globally, meaning that we must call functions to init it and to clear it everytime we want to use it.
// TODO: It would be better if we just have a malloc failsafe where we allocate more memory if needed.
char* StaticFormat(const char* format,...) __attribute__ ((format (printf, 1, 2)));
//char* StaticFormat(String format,...);

// Shorthand
#define SF(...) StaticFormat(__VA_ARGS__) 

// Shorthand for CString ("converts" a String to a C string using StaticFormat). Instead of having to provide two different functions to handle "const char* str" and "String" 
#define CS(STR) StaticFormat("%.*s",UN(STR))

// ======================================
// Arenas

inline size_t Kilobyte(int val){return val * 1024;};
inline size_t Megabyte(int val){return Kilobyte(val) * 1024;};
inline size_t Gigabyte(int val){return Megabyte(val) * 1024;};

inline size_t BitSizeToByteSize(int bitSize){return ((bitSize + 7) / 8);};
inline size_t BitSizeToDWordSize(int bitSize){return ((bitSize + 31) / 32);};

int AlignToNextPage(int amount);
int GetPageSize();
void* AllocatePages(int pages);
void DeallocatePages(void* ptr,int pages);
long PagesAvailable();

struct Arena{
  Byte* mem;
  size_t used;
  size_t totalAllocated;
  size_t maximum;
  
  const char* fileCreationPlace;
  u16 lineCreationPlace;
}; 

struct ArenaMark{
  Arena* arena;
  Byte* mark;
}; 

ArenaMark MarkArena(Arena* arena);
void PopMark(ArenaMark mark);

// Pass nullptr to get one arena, pass an arena to get a guaranteed different arena to the one passed
// Calling code must pass any arena that it contains to this function to make sure that the arena returned is different. We only receive one currently because we only expect to support out/temp flows (only 2 arenas required).
// Check the TEMP_REGION macros and their usage to better understand how to use this approach for memory management.
// Credit to Ryan Fleury for this technique.
Arena* GetArena(Arena* diff);
Arena* GetArena2(Arena* diff,Arena* diff2);

Arena* GetSingleUseArena();
void FreeSingleUseArena(Arena* arena);

extern Arena* contextArenas[2];
extern Arena singleUseCasesArenas[8];
extern u8 singleUseArenaBeingUsed;

struct ArenaMarker{
  ArenaMark mark;
  const char* functionName;
  const char* file;
  int line;
  
  ArenaMarker(Arena* arena,const char* file,const char* functionName,int line){
    this->mark = MarkArena(arena);
    this->functionName = functionName;
    this->line = line;
    this->file = file;
  };
  ~ArenaMarker(){
    PopMark(this->mark);};
  operator bool(){return true;}; // For the region trick
};

#define __marker(LINE) marker_ ## LINE
#define _marker(LINE) __marker( LINE )
#define BLOCK_REGION(ARENA) ArenaMarker _marker(__LINE__)(ARENA,__FILE__,__FUNCTION__,__LINE__)

#define region(ARENA) if(ArenaMarker _marker(__LINE__){ARENA,__FILE__,__FUNCTION__,__LINE__})

struct FreeArenaMark{
  Arena* arena;
  
  FreeArenaMark(Arena* arena){
    this->arena = arena;
  };
  ~FreeArenaMark(){
    FreeSingleUseArena(this->arena);
  };
};

#define __marker3(LINE) marker3_ ## LINE
#define _marker3(LINE) __marker3( LINE )

#define FREE_ARENA(NAME) Arena* NAME = GetSingleUseArena(); \
  FreeArenaMark _marker3(__LINE__)(NAME)

#define TEMP_REGION(NAME,OUT_ARENA) \
  Arena* NAME = GetArena(OUT_ARENA); \
  BLOCK_REGION(NAME)

#define TEMP_REGION2(NAME,OUT_ARENA,OUT_ARENA2) \
  Arena* NAME = GetArena2(OUT_ARENA,OUT_ARENA2); \
  BLOCK_REGION(NAME)

// ======================================
// StringBuilder

#define STRING_NODE_SIZE (1024 - sizeof(void*) - sizeof(i16)) 
struct StringNode{
  StringNode* next;
  i16 used;
  char buffer[STRING_NODE_SIZE];
};

struct StringBuilder{
  Arena* arena;
  StringNode* head;
  StringNode* tail;
  bool debugPrint;
    
  // Allocates using the arena provided. EndString joins all these into one final string in the out arena
  void PushChar(char ch);
  void PushString(String str);
  void PushString(const char* format,...) __attribute__ ((format (printf, 2, 3)));
  void vPushString(const char* format,va_list args);

  char GetLastCharacterOrElse(char other);
  
  void PushSpaces(int amount);
};

StringBuilder* StartString(Arena* arena);
String PushString(Arena* out,StringBuilder* builder);
bool Empty(StringBuilder* b);

// ======================================
// Bitarray

class BitArray;
class BitIterator{
public:
  BitArray* array;
  int currentByte;
  int currentBit;

public:
  bool operator!=(BitIterator& iter);
  void operator++();
  int operator*(); // Returns index where it is set to one;
};

struct BitArray{
public:
  Byte* memory;
  int bitSize;
  int byteSize;

public:
  void Init(Byte* memory,int bitSize);
  void Init(Arena* arena,int bitSize);

  void Fill(bool value);
  void Copy(BitArray array);

  int Get(int index);
  void Set(int index,bool value);

  int GetNumberBitsSet();

  int FirstBitSetIndex();
  int FirstBitSetIndex(int startIncluded);

  void operator&=(BitArray& other);

  BitIterator begin();
  BitIterator end();
};

// ======================================
// ArenaList

template<typename T>
struct SingleLink{
  SingleLink<T>* next;
  T elem;
};

// A list inside an arena. Normally used with a temp arena and then converted to an array in an out arena 
template<typename T>
struct ArenaList{
  SingleLink<T>* head;
  SingleLink<T>* tail;
  int count;
  Arena* arena; // For now store arena inside structure. 

  T* PushElem();
};

template<typename T>
struct ArenaListIterator{
  SingleLink<T>* ptr;

  bool operator!=(ArenaListIterator& iter){
    return iter.ptr != this->ptr;
  }
  void operator++(){
    ptr = ptr->next;
  }
  T& operator*(){
    return ptr->elem;
  }
};

/*
  Hashmap
*/

template<typename Key,typename Data>
class HashmapIterator{
public:
  Pair<Key,Data>* pairs;
  int index;

public:
  bool operator!=(HashmapIterator& iter);
  void operator++();
  Pair<Key,Data*> operator*();
};

template<typename Data>
struct GetOrAllocateResult{
  Data* data;
  bool alreadyExisted;
};

template<typename Key,typename Data>
struct MyHashmapIterator{
  HashmapIterator<Key,Data> iter;
  HashmapIterator<Key,Data> end;

  bool HasNext(){
    return (iter != end);
  };

  Pair<Key,Data*> Next(){
    auto res = *iter;
    ++iter;
    return res;
  };
};

// An hashmap implementation for arenas. Does not allocate any memory after construction (fixed max size) and also iterates by order of insertion. Construct with PushHashmap function
template<typename Key,typename Data>
struct Hashmap{
  int nodesAllocated;
  union{
    int nodesUsed;
    int size;
  };
  Pair<Key,Data>** buckets;
  Pair<Key,Data>*  data;
  Pair<Key,Data>** next; // Next is separated from data, to allow easy iteration of the data
  // Remaining data in the arena is:
  // Pair<Key,Data>* bucketsData[nodesAllocated];
  // Pair<Key,Data>* nextArray[nodesAllocated];
  // Pair<Key,Data> dataData[nodesAllocated];
  
  // Construct by calling PushHashmap
  
  Data* Insert(Key key,Data data);
  Data* InsertIfNotExist(Key key,Data data);
  bool  CheckOrInsert(Key key,Data data); // Returns true if key already exists, otherwise inserts and returns false.
  
  Data* Get(Key key);
  Data* GetOrInsert(Key key,Data data);
  Data& GetOrFail(Key key);
  GetOrAllocateResult<Data> GetOrAllocate(Key key); // More efficient way for the Get, check if null, Insert pattern

  void Clear();

  bool Exists(Key key);
};

template<typename Key,typename Data>
Hashmap<Key,Data>* PushHashmap(Arena* arena,int maxAmountOfElements);

/*
  Set
*/

// Set implementation for arenas
template<typename Data>
struct Set{
  // TODO: Better impl would not use a map due to wasted space, but its fine for now
  Hashmap<Data,int>* map;

  void Insert(Data data);
  
  bool ExistsOrInsert(Data data); // Returns true if exists otherwise false and inserts
  bool Exists(Data data);
};

template<typename Data>
class SetIterator{
public:
  HashmapIterator<Data,int> innerIter;

public:
  bool operator!=(SetIterator& iter);
  void operator++();
  Data operator*();
};


template<typename Data>
Set<Data>* PushSet(Arena* arena,int maxAmountOfElements);

/*
  TrieMap
*/

template<typename Key,typename Data>
struct TrieMapNode{
  TrieMapNode<Key,Data>* childs[4];
  Pair<Key,Data> pair;
  TrieMapNode<Key,Data>* next;
  bool valid;
};

template<typename Key,typename Data>
struct TrieMapIterator{
  TrieMapNode<Key,Data>* ptr;

  bool operator!=(TrieMapIterator& iter);
  void operator++();
  Pair<Key,Data> operator*(); // TODO: Put data as a pointer, to allow code to change it if needed
};

template<typename Key,typename Data>
struct TrieMap{
  TrieMapNode<Key,Data>* childs[4];

  Arena* arena;
  TrieMapNode<Key,Data>* head;
  TrieMapNode<Key,Data>* tail;
  int inserted; // Technically size, not a total count of how many where inserted
  
  Data* Insert(Key key,Data data);
  Data* InsertIfNotExist(Key key,Data data);
  
  Data* Get(Key key);
  Data* GetOrInsert(Key key,Data data);
  Data& GetOrFail(Key key);
  Data& GetOrElse(Key key,Data&& other);
  GetOrAllocateResult<Data> GetOrAllocate(Key key); // More efficient way for the Get, check if null, Insert pattern

  bool Remove(Key key);
  void RemoveOrFail(Key key);

  void Clear(); // TODO: Not properly tested.
  
  bool Exists(Key key);

  Array<Pair<Key,Data>> AsArray(Arena* out);
};

template<typename Key,typename Data>
TrieMap<Key,Data>* PushTrieMap(Arena* arena);

/*
  BiMap
*/

template<typename Key,typename Data>
struct BiMapNode{
  Key key;
  Data data;

  BiMapNode<Key,Data>* keyNext;
  BiMapNode<Key,Data>* dataNext;
  BiMapNode<Key,Data>* listNext;
};

template<typename Key,typename Data>
struct BiMapIterator{
  BiMapNode<Key,Data>* ptr;

  bool operator!=(BiMapIterator& iter);
  void operator++();
  Pair<Key,Data> operator*();
};

template<typename Key,typename Data>
struct BiMap{
  Arena* arena;
  int bucketCount;
  BiMapNode<Key,Data>** keyBucket;
  BiMapNode<Key,Data>** dataBucket;
  BiMapNode<Key,Data>* listHead;
  BiMapNode<Key,Data>* listTail;

  // Returns false on failure to insert. We do not allow repeated anything, neither key or data can repeat.
  // TODO: It might be useful to implement a different strategy to handle repeated stuff, but for now we only
  //       care about no duplication
  bool Insert(Key key,Data data);

  Data* Get(Key key);
  Key* GetReverse(Data data);
};

template<typename Key,typename Data>
BiMap<Key,Data>* PushBiMap(Arena* arena,int bucketCount = 16);

/*
  TrieSet
 */

template<typename Data>
struct TrieSetIterator{
  TrieMapIterator<Data,int> innerIter;

public:
  bool operator!=(TrieSetIterator& iter);
  void operator++();
  Data operator*();
};
  
template<typename Data>
struct TrieSet{
  TrieMap<Data,int>* map;

  void Insert(Data data);

  bool ExistsOrInsert(Data data);
  bool Exists(Data data);
};

template<typename Data>
TrieSet<Data>* PushTrieSet(Arena* arena);

template<typename T>
struct Range{
  union{
    T high;
    T start;
    T top;
  };

  union{
    T low;
    T end;
 	T bottom;
  };
};

enum FileContentState{
  FileContentState_NOT_SET,
  FileContentState_OK,
  FileContentState_FAILED_TO_LOAD
};

struct FILE_Handle{
  int id;
};

// Meta depends on this. Careful when changing stuff.
struct FileContent{
  String fileName;
  // Without filename
  String originalRelativePath;
  String commonFolder; // TODO: Remove if possible, I do not think that this is actually used for anything right now.
  String content;

  FileContentState state;
  FILE_Handle id;
};

enum Direction{
  Direction_NONE,
  Direction_OUTPUT = 1,
  Direction_INPUT = 2,

  Direction_WRITE = 1,
  Direction_READ = 2
};

template<typename T> inline void Memset(T* buffer,T elem,int bufferSize);
template<typename T> inline void Memset(Array<T> buffer,T elem);
template<typename T> inline void Memcpy(T* dest,T* src,int numberElements);
template<typename T> Array<T> Offset(Array<T> in,int amount);
template<typename T> inline void ReverseInPlace(Array<T>& arr);
template<typename T> bool Contains(Array<T> array,T toCheck);

inline void MemZero(void* ptr,ssize_t size){u8* view = (u8*) ptr; for(ssize_t i = 0; i < size; i++) view[i] = 0;};

// ======================================
// OS 

String        OS_GetAbsolutePath(String path,Arena* out);
String        OS_NormalizePath(String in,Arena* out);
Array<String> OS_GetFilenamesInsideDir(String dirPath,Arena* out);
void          OS_SetScriptPermissions(FILE* file);
bool          OS_RemoveDirectory(const char* path);
long int      OS_GetFileSize(FILE* file);
char*         OS_GetCurrentDirectory();
void          OS_MakeDirectory(const char* path);
void          OS_CreateDirectories(const char* path);
String        OS_ExtractFilenameOnly(String filepath);
String        OS_GetFilename(String fullpath);

// ======================================
// Random

void SeedRandomNumber(uint seed);
uint GetRandomNumber();
int  RandomNumberBetween(int minimumIncluded,int maximumNotIncluded);

// ======================================
// Math

int    RoundUpDiv(int dividend,int divisor);
int    log2i(int value);
int    AlignNextPower2(int val);
int    Align(int val,int alignment);
uint   AlignBitBoundary(unsigned int val,int numberBits); // Align value so the lower numberBits are all zeros
bool   IsPowerOf2(int val);
float  Sqrt(float n);
float  Abs(float val);
double Abs(double val);
int    Clamp(int min,int val,int max);
int    Abs(int val);
int    Abs(uint val);

bool FloatEqual(float f0,float f1,float epsilon = 0.00001f);
bool FloatEqual(double f0,double f1,double epsilon = 0.00001);

int SwapEndianess(int val);
u64 SwapEndianess(u64 val);

// ======================================
// Arena

#define InitArena(SIZE) InitArena_(SIZE,__FILE__,__LINE__);
Arena InitArena_(size_t size,const char* file,int line);

void AlignArena(Arena* arena,int alignment);
void Reset(Arena* arena);
void Free(Arena* arena);
size_t MemoryUsage(Arena* arena);
Byte* PushBytes(Arena* arena, size_t size);
size_t SpaceAvailable(Arena* arena);

// All push strings append a null byte. Do not rely on this behaviour.
String PushString(Arena* arena,String ss);
String PushString(Arena* arena,const char* format,...) __attribute__ ((format (printf, 2, 3)));
String vPushString(Arena* arena,const char* format,va_list args);

template<typename T>
Array<T> PushArray(Arena* arena,int size){if(size == 0) return {}; AlignArena(arena,alignof(T)); Array<T> res = {}; res.size = size; res.data = (T*) PushBytes(arena,sizeof(T) * size); Memset(res,(T){}); return res;};

template<typename T>
T* PushStruct(Arena* arena){AlignArena(arena,alignof(T)); T* res = (T*) PushBytes(arena,sizeof(T)); MemZero(res,sizeof(T)); return res;};

// ======================================
// String

bool Empty(String str);
inline bool IsNil(String str){return Empty(str);}

bool CompareString(String str1,String str2);
int  CompareStringOrdered(String str1,String str2);

Array<String> Split(String content,char sep,Arena* out); // For now only split over one char. 

String Cut(String base,int fromStart,int fromEnd);
String SubString(String base,int size);
String TrimWhitespaces(String in);
String GetCommonPath(String path1,String path2,Arena* out);

String JoinStrings(Array<String> strings,String separator,Arena* out);
String JoinStrings(ArenaList<String>* strings,String separator,Arena* out);

bool Contains(String str,String toCheck);

int  ParseInt(String str);
bool IsNumber(String str);

// ======================================
// String Escaping/Printing

String PushEscapedString(Arena* out,String toEscape,char spaceSubstitute);
void   PrintEscapedString(String toEscape,char spaceSubstitute);

String ReprMemorySize(size_t val,Arena* out);

String PushBinaryRepr(Arena* out,int number);

// ======================================
// BitArray

BitArray BitArray_From_BinaryString(String in,Arena* out); // 0 bit is leftmost from the string
String   BinaryString_From_BitArray(BitArray in,Arena* out); // Index 0 is rightmost character on string
String   Repr(BitArray in,Arena* out);

// ======================================
// Base64

// NOTE: Probably does not match other implementations since we "feed" the base64 bit by bit from the right side.
//       This means that 1,01 and 001 have the same base64 result. This does not seem to match online binary to
//       base64 tools, but I did not find a standard when feeding variable bitsized binary data, so idk.
String   Base64_From_BitArray(BitArray in,Arena* out);
BitArray BitArray_From_Base64(String in,int bitsize,Arena* out);

// ======================================
// Dim (tensors)

// False if last increment
bool DIM_IsValid(Array<int> indexes,Array<int> end);
bool DIM_IncrementInPlace(Array<int> indexes,Array<int> start,Array<int> end);

Array<int> PushArrayRange(int start,int end,Arena* out);

// ======================================
// Misc 
char           GetHexadecimalChar(int value);
unsigned char* GetHexadecimal(const unsigned char* text, int str_size); // Helper function to display result
int NumberDigitsRepresentation(i64 number); // Number of digits if printed (negative includes - sign )

// ======================================
// Compare

inline bool operator==(String first,String second){
   if(first.size != second.size){
      return false;
   }

   for(int i = 0; i < first.size; i++){
      if(!(first.data[i] == second.data[i])){
         return false;
      }
   }
   return true;
}

inline bool operator!=(String first,String second){
  bool res = !operator==(first,second);
  return res;
}

inline bool operator<(String first,String second){
  bool res = (strncmp(first.data,second.data,MIN(first.size,second.size)) < 0);
  return res;
}

template<typename T>
bool operator==(Array<T> first,Array<T> second){
   if(first.size != second.size){
      return false;
   }

   for(int i = 0; i < first.size; i++){
      if(!(first.data[i] == second.data[i])){
         return false;
      }
   }
   return true;
}

template<typename F,typename S>
static bool operator==(const Pair<F,S>& p1,const Pair<F,S>& p2){
   bool res = (p1.first == p2.first && p1.second == p2.second);
   return res;
}

inline bool Equal(int lhs,int rhs){
  bool res = (lhs == rhs);
  return res;
}
inline bool Equal(void* lhs,void* rhs){
  bool res = (lhs == rhs);
  return res;
}
inline bool Equal(String first,String second){
  return (first == second);
}

// ======================================
// Hash

inline u64 Hash(void* ptr){
  return (u64) ptr;
}

inline u64 Hash(int in){
  return (u64) in;
}

inline u64 Hash(u32 in){
  return (u64) in;
}

inline u64 Hash(bool b){
  return (b ? 1 : 0);
}

inline u64 Hash(String str){
  u64 res = 0;

  u64 prime = 5;
  for(int i = 0; i < str.size; i++){
    res += (std::size_t) str[i] * prime;
    res <<= 4;
    prime += 6; // Some not prime, but will find most of them
  }

  return res;
}

template<typename First,typename Second>
inline u64 Hash(Pair<First,Second> p){
  u64 first = Hash(p.first);
  u64 second = Hash(p.second);
  return first + second;
}

// ======================================
// Template implementations

#define FOREACH_LIST(TYPE,ITER,START) for(TYPE ITER = START; ITER; ITER = ITER->next)
#define FOREACH_LIST_INDEXED(TYPE,ITER,START,INDEX) for(TYPE ITER = START; ITER; ITER = ITER->next,INDEX += 1)

template<typename T>
ArenaListIterator<T> begin(ArenaList<T>* list){if(!list){return end(list);};return ArenaListIterator<T>{list->head};};

template<typename T>
ArenaListIterator<T> end(ArenaList<T>* list){return ArenaListIterator<T>{nullptr};};

template<typename T>
Array<T> Reverse(Array<T> arr,Arena* out){
  Array<T> res = PushArray<T>(out,arr.size);
  
  for(int i = 0; i < arr.size; i++){
    res[arr.size - i - 1] = arr[i];
  }

  return res;
}

template<typename T>
int Size(T* start){
   int size = 0;
   FOREACH_LIST(T*,ptr,start){
      size += 1;
   }
   return size;
}

template<typename T>
int Size(ArenaList<T>* list){
  if(!list){
    return 0;
  }

  SingleLink<T>* ptr = list->head;

  int count = 0;
  while(ptr){
    count += 1;
    ptr = ptr->next;
  }
  return count;
}

template<typename T>
Array<T> CopyArray(Array<T> arr,Arena* out){
  Array<T> res = PushArray<T>(out,arr.size);
  for(int i = 0; i < arr.size; i++){
    res[i] = arr[i];
  }
  return res;
}

template<typename T>
ArenaList<T>* PushList(Arena* out){
  ArenaList<T>* res = PushStruct<ArenaList<T>>(out);
  *res = {};
  res->arena = out;
  
  return res;
}

template<typename T>
T* ArenaList<T>::PushElem(){
  SingleLink<T>* s = PushStruct<SingleLink<T>>(this->arena);
  *s = {};
  
  if(!this->head){
    this->head = s;
    this->tail = s;
  } else {
    this->tail->next = s;
    this->tail = s;
  }

  this->count += 1;
  return &s->elem;
}

template<typename T>
bool Empty(Array<T> arr){
  bool empty = (arr.size == 0);
  return empty;
}

template<typename T>
bool Empty(ArenaList<T>* list){
  if(list == nullptr || list->head == nullptr){
    return true;
  }
  return false;
}
  
template<typename T>
Array<T> PushArray(Arena* out,ArenaList<T>* list){
  if(Empty(list)){
    return {};
  }

  Array<T> arr = PushArray<T>(out,list->count);
  int index = 0;
  for(SingleLink<T>* iter = list->head; iter; index++,iter = iter->next){
    arr[index] = iter->elem;
  }
  return arr;
}

template<typename T,typename P>
Array<Pair<T,P>> PushArray(Arena* out,ArenaList<Pair<T,P>>* list){
  int size = Size(list);
  
  Array<Pair<T,P>> arr = PushArray<Pair<T,P>>(out,size);

  int i = 0;
  FOREACH_LIST_INDEXED(auto*,iter,list->head,i){
    arr[i] = {iter->elem.first,iter->elem.second};
  }

  return arr;
}

template<typename T>
Array<T> PushArray(Arena* out,Set<T>* set){
  auto arr = PushArray<T>(out,set->map->nodesUsed);

  int index = 0;
  for(auto pair : set->map){
    arr[index++] = pair.first;
  }

  return arr;
}

template<typename T>
Array<T> PushArray(Arena* out,TrieSet<T>* set){
  auto arr = PushArray<T>(out,set->map->inserted);

  int index = 0;
  for(auto pair : set->map){
    arr[index++] = pair.first;
  }

  return arr;
}

template<typename T>
Set<T>* PushSet(Arena* out,ArenaList<T>* list){
  int size = Size(list);

  Set<T>* set = PushSet<T>(out,size);

  int i = 0;
  FOREACH_LIST_INDEXED(auto*,iter,list->head,i){
    set->Insert(iter->elem);
  }

  return set;
}

// If we find ourselves using this too much, maybe consider changing between AoS and SoA
template<typename T,typename R>
Array<R> Extract(Array<T> array,Arena* out,R T::* f){
  Array<R> result = PushArray<R>(out,array.size);
  for(int i = 0; i < array.size; i++){
    result[i] = array[i].*f;
  }
  return result;
}

// Compares arrays directly, no "set" semantics or nothing. Mostly for simple tests where we need to check if different functions return the exact same values to confirm correctness.
template<typename T>
bool Equal(Array<T> left,Array<T> right){
  if(left.size != right.size){
    return false;
  }

  int size = left.size;
  for(int i = 0; i < size; i++){
    if(!(left[i] == right[i])){
      return false; 
    }
  }
  
  return true;
}

template<typename T>
Array<T> RemoveElement(Array<T> in,int index,Arena* out){
  Assert(index < in.size);
  
  if(in.size <= 1){
    return {};
  }

  Array<T> res = PushArray<T>(out,in.size - 1);
  
  int inserted = 0;
  for(int i = 0; i < in.size; i++){
    if(i == index){
      continue;
    }

    res[inserted++] = in[i];
  }

  return res;
}

template<typename T>
Array<T> RemoveElement(Array<T> in,int index){
  Assert(index < in.size);

  if(in.size <= 1){
    return {};
  }

  for(int i = index; i < in.size - 1; i++){
    SWAP(in[i],in[i+1]);
  }
  in.size -= 1;

  return in;
}

static inline String Reverse(String in,Arena* out){
  char* mem = (char*) PushBytes(out,in.size);
  int size = in.size;

  for(int i = 0; i < size; i++){
    mem[size - i - 1] = in[i];
  }

  String res = String(mem,size);
  return res;
}

template<typename Key,typename Data>
MyHashmapIterator<Key,Data> Iterate(Hashmap<Key,Data>* hashmap){
  MyHashmapIterator<Key,Data> res = {};

  res.iter = begin(hashmap);
  res.end  = end(hashmap);
  return res;
}

template<typename Key,typename Data>
MyHashmapIterator<Key,Data> Iterate(Hashmap<Key,Data>& hashmap){
  MyHashmapIterator<Key,Data> res = {};

  res.iter = begin(&hashmap);
  res.end  = end(&hashmap);
  return res;
}

template<typename Key,typename Data>
bool HashmapIterator<Key,Data>::operator!=(HashmapIterator& iter){
  bool res = (iter.index != this->index);
  return res;
}

template<typename Key,typename Data>
void HashmapIterator<Key,Data>::operator++(){
  index += 1;
}

template<typename Key,typename Data>
Pair<Key,Data*> HashmapIterator<Key,Data>::operator*(){
  Pair<Key,Data*> p = {pairs[index].first,&pairs[index].second};
  return p;
}

template<typename Key,typename Data>
Hashmap<Key,Data>* PushHashmap(Arena* arena,int maxAmountOfElements){
  Hashmap<Key,Data>* map = PushStruct<Hashmap<Key,Data>>(arena);
  *map = {};

  if(maxAmountOfElements > 0){
    int size = AlignNextPower2(maxAmountOfElements) * 2;

    map->nodesAllocated = size;
    map->nodesUsed = 0;
    map->buckets = PushArray<Pair<Key,Data>*>(arena,size).data;
    map->next = PushArray<Pair<Key,Data>*>(arena,size).data;
    map->data = PushArray<Pair<Key,Data>>(arena,size).data;

    map->Clear();
  }

  return map;
}

template<typename Key,typename Data>
void Hashmap<Key,Data>::Clear(){
  Memset<Pair<Key,Data>*>(this->buckets,nullptr,this->nodesAllocated);
  Memset<Pair<Key,Data>*>(this->next,nullptr,this->nodesAllocated);
  nodesUsed = 0;
}

template<typename Key,typename Data>
Data* Hashmap<Key,Data>::Insert(Key key,Data data){
  int mask = this->nodesAllocated - 1;
  u64 index = Hash(key) & mask; // Size is power of 2

  Pair<Key,Data>* ptr = this->buckets[index];

  if(ptr == nullptr){
    Assert(this->nodesUsed < this->nodesAllocated);
    Pair<Key,Data>* node = &this->data[this->nodesUsed++];

    node->key = key;
    node->data = data;

    this->buckets[index] = node;

    return &node->data;
  } else {
    int previousNextIndex = 0;
    for(; ptr;){
      if(ptr->key == key){ // Same key
            ptr->data = data; // No duplicated keys, overwrite data
            return &ptr->data;
      }

      previousNextIndex = ptr - this->data;
      ptr = this->next[previousNextIndex];
    }

    Assert(this->nodesUsed < this->nodesAllocated);

    int newNodeIndex = this->nodesUsed++;
    Pair<Key,Data>* newNode = &this->data[newNodeIndex];
    newNode->key = key;
    newNode->data = data;

    this->next[previousNextIndex] = newNode;

    return &newNode->data;
  }

  return nullptr;
}

template<typename Key,typename Data>
Data* Hashmap<Key,Data>::InsertIfNotExist(Key key,Data data){
  // TODO: Could be optimized
  Data* ptr = Get(key);

  if(ptr == nullptr){
    return Insert(key,data);
  }

  return nullptr;
}

template<typename Key,typename Data>
bool Hashmap<Key,Data>::CheckOrInsert(Key key,Data data){
  // TODO: Could be optimized
  Data* ptr = Get(key);

  if(ptr == nullptr){
    Insert(key,data);
    return false;
  }

  return true;
}

template<typename Key,typename Data>
bool Hashmap<Key,Data>::Exists(Key key){
  Data* ptr = Get(key);

  if(ptr == nullptr){
    return false;
  }
  return true;
}

template<typename Key,typename Data>
Data* Hashmap<Key,Data>::Get(Key key){
  if(this->nodesUsed == 0){
    return nullptr;
  }

  int mask = this->nodesAllocated - 1;
  u64 index = Hash(key) & mask; // Size is power of 2
  
  Pair<Key,Data>* ptr = this->buckets[index];
  for(; ptr;){
    if(ptr->key == key){ // Same key
         return &ptr->data;
    }

    int index = ptr - this->data;
    ptr = this->next[index];
  }

  return nullptr;
}

template<typename Key,typename Data>
Data* Hashmap<Key,Data>::GetOrInsert(Key key,Data data){
  Data* ptr = Get(key);

  if(ptr == nullptr){
    return Insert(key,data);
  }

  return ptr;
}

template<typename Key,typename Data>
Data& Hashmap<Key,Data>::GetOrFail(Key key){
  Data* ptr = Get(key);
  Assert(ptr);
  return *ptr;
}

template<typename Key,typename Data>
GetOrAllocateResult<Data> Hashmap<Key,Data>::GetOrAllocate(Key key){
  //TODO: implement this more efficiently, instead of using separated calls
  Data* ptr = Get(key);

  GetOrAllocateResult<Data> res = {};

  if(ptr){
    res.alreadyExisted = true;
  } else {
    ptr = Insert(key,(Data){});
  }

  res.data = ptr;
  return res;
}

template<typename Key,typename Data>
HashmapIterator<Key,Data> begin(Hashmap<Key,Data>* hashmap){
  HashmapIterator<Key,Data> iter = {};

  if(hashmap){
    iter.pairs = hashmap->data;
  }
  return iter;
}

template<typename Key,typename Data>
HashmapIterator<Key,Data> end(Hashmap<Key,Data>* hashmap){
  HashmapIterator<Key,Data> iter = {};

  if(hashmap){
    iter.pairs = hashmap->data;
    iter.index = hashmap->nodesUsed;
  }

  return iter;
}

/*
  TrieMap
*/

template<typename Key,typename Data>
TrieMap<Key,Data>* PushTrieMap(Arena* arena){
  TrieMap<Key,Data>* map = PushStruct<TrieMap<Key,Data>>(arena);
  *map = {};
  map->arena = arena;

  return map;
}

template<typename Key,typename Data>
using ChildrenPtr = TrieMapNode<Key,Data>*[4];
  
template<typename Key,typename Data>
Data* TrieMap<Key,Data>::Insert(Key key,Data data){
  u64 index = Hash(key);

  TrieMapNode<Key,Data>* (*current)[4] = &this->childs;

  for(; 1; index >>= 2){
    int select = index & 3;
    if((*current)[select] == nullptr || !(*current)[select]->valid){
      TrieMapNode<Key,Data>* node = PushStruct<TrieMapNode<Key,Data>>(arena);
      *node = {};
      node->pair.first = key;
      node->pair.second = data;
      node->valid = true;

      if(!this->head){
        this->head = node;
        this->tail = node;
      } else {
        this->tail->next = node;
        this->tail = node;
      }

      (*current)[select] = node;
      inserted += 1;
      return &node->pair.second;
    } else if(Equal((*current)[select]->pair.first,key)){
      (*current)[select]->pair.second = data;
      return &(*current)[select]->pair.second;
    } else {
      current = &((*current)[select]->childs);
    }
  }
  
  NOT_POSSIBLE("Should not reach here");
}

template<typename Key,typename Data>
Data* TrieMap<Key,Data>::InsertIfNotExist(Key key,Data data){
  u64 index = Hash(key);

  TrieMapNode<Key,Data>* (*current)[4] = &this->childs;
  for(; 1; index >>= 2){
    int select = index & 3;
    if((*current)[select] == nullptr || !(*current)[select]->valid){
      TrieMapNode<Key,Data>* node = PushStruct<TrieMapNode<Key,Data>>(arena);
      *node = {};
      node->pair.first = key;
      node->pair.second = data;
      node->valid = true;

      if(!this->head){
        this->head = node;
        this->tail = node;
      } else {
        this->tail->next = node;
        this->tail = node;
      }
      
      (*current)[select] = node;
      inserted += 1;
      return &node->pair.second;
    } else if((*current)[select]->pair.first == key) {
      return &(*current)[select]->pair.second;
    } else {
      current = &((*current)[select]->childs);
    }
  }

  NOT_POSSIBLE("Should not reach here");
}
  
template<typename Key,typename Data>
Data* TrieMap<Key,Data>::Get(Key key){
  u64 index = Hash(key);

  TrieMapNode<Key,Data>* (*current)[4] = &this->childs;
  for(; 1; index >>= 2){
    int select = index & 3;
    if((*current)[select] == nullptr){
      return nullptr;
    } else if((*current)[select]->valid && Equal((*current)[select]->pair.first,key)) {
      return &(*current)[select]->pair.second;
    } else {
      current = &((*current)[select]->childs);
    }
  }

  NOT_POSSIBLE("Should not reach here");
}

template<typename Key,typename Data>
Data* TrieMap<Key,Data>::GetOrInsert(Key key,Data data){
  Data* got = Get(key);

  if(got == nullptr){
    got = Insert(key,data);
  }

  return got;
}

template<typename Key,typename Data>
Data& TrieMap<Key,Data>::GetOrFail(Key key){
  Data* got = Get(key);

  Assert(got);
  return *got;
}

template<typename Key,typename Data>
Data& TrieMap<Key,Data>::GetOrElse(Key key,Data&& other){
  Data* got = Get(key);

  if(!got){
    return other;
  }
  return *got;
}

template<typename Key,typename Data>
GetOrAllocateResult<Data> TrieMap<Key,Data>::GetOrAllocate(Key key){
  // TODO: Could improve performance
  GetOrAllocateResult<Data> res = {};
  
  Data* got = Get(key);
  if(got){
    res.data = got;
    res.alreadyExisted = true;
  } else {
    res.data = Insert(key,{});
    res.alreadyExisted = false;
  }
  
  return res;
}

template<typename Key,typename Data>
bool TrieMap<Key,Data>::Remove(Key key){
  if(!head){
    Assert(!tail);
    return false;
  }
  
  TrieMapNode<Key,Data>* node = nullptr;
  TrieMapNode<Key,Data>* previous = nullptr;
  bool found = false;
  if(head->pair.key == key && head->valid){
    node = head;
    found = true;
  } else {
    for(node = head; node; node = node->next){
      if(node->valid && node->pair.key == key){
        found = true;
        break;
      }
      previous = node;
    }
  }

  if(!found){
    return false;
  }
  
  if(!previous){
    if(head == tail){
      head = nullptr;
      tail = nullptr;
    } else {
      head = node->next;
    }
  } else if(node == tail){
    previous->next = nullptr;
    tail = previous;
  } else{
    previous->next = node->next;
  }
  
  node->valid = false;
  node->next = nullptr;
  this->inserted -= 1;
  
  return true;
}

template<typename Key,typename Data>
void TrieMap<Key,Data>::RemoveOrFail(Key key){
  bool res = Remove(key);
  Assert(res);
}

template<typename Key,typename Data>
void TrieMap<Key,Data>::Clear(){
  for(auto* node = head; node; node = node->next){
    node->valid = false;
  }
  
  this->head = nullptr;
  this->tail = nullptr;
  this->inserted = 0;
}
  
template<typename Key,typename Data>
bool TrieMap<Key,Data>::Exists(Key key){
  Data* data = Get(key);
  bool res = (data != nullptr);
  return res;
}

template<typename Key,typename Data>
Array<Pair<Key,Data>> TrieMap<Key,Data>::AsArray(Arena* out){
  Array<Pair<Key,Data>> result = PushArray<Pair<Key,Data>>(out,this->inserted);

  int index = 0;
  for(auto pair : this){
    result[index++] = (Pair<Key,Data>){pair.first,pair.second};
  }
  
  return result;
}

template<typename Key,typename Data>
TrieMapIterator<Key,Data> begin(TrieMap<Key,Data>* map){
  TrieMapIterator<Key,Data> iter = {};

  if(map) iter.ptr = map->head;

  return iter;
}

template<typename Key,typename Data>
TrieMapIterator<Key,Data> end(TrieMap<Key,Data>* map){
  TrieMapIterator<Key,Data> iter = {};
  
  return iter;
}

template<typename Key,typename Data>
bool TrieMapIterator<Key,Data>::operator!=(TrieMapIterator& iter){
  return this->ptr != iter.ptr;
}

template<typename Key,typename Data>
void TrieMapIterator<Key,Data>::operator++(){
  if(this->ptr) this->ptr = this->ptr->next;
}

template<typename Key,typename Data>
Pair<Key,Data> TrieMapIterator<Key,Data>::operator*(){
  return this->ptr->pair;
}

/*
  Set
*/

template<typename Data>
void Set<Data>::Insert(Data data){
  map->Insert(data,0);
}

template<typename Data>
bool Set<Data>::ExistsOrInsert(Data data){
  if(Exists(data)){
    return true;
  }

  Insert(data);
  return false;
}

template<typename Data>
bool Set<Data>::Exists(Data data){
  int* possible = map->Get(data);
  bool res = (possible != nullptr);
  return res;
}

template<typename Data>
Set<Data>* PushSet(Arena* arena,int maxAmountOfElements){
  Set<Data>* set = PushStruct<Set<Data>>(arena);
  set->map = PushHashmap<Data,int>(arena,maxAmountOfElements);

  return set;
}

template<typename Data>
bool SetIterator<Data>::operator!=(SetIterator<Data>& iter){
  return (this->innerIter != iter.innerIter);
}

template<typename Data>
void SetIterator<Data>::operator++(){
  ++this->innerIter;  
}

template<typename Data>
Data SetIterator<Data>::operator*(){
  return (*this->innerIter).first;
}

template<typename Data>
SetIterator<Data> begin(Set<Data>* set){
  SetIterator<Data> iter = {};
  if(set == nullptr){
    return iter;
  }

  iter.innerIter = begin(set->map);
  return iter;
}

template<typename Data>
SetIterator<Data> end(Set<Data>* set){
  SetIterator<Data> iter = {};
  if(set == nullptr){
    return iter;
  }

  iter.innerIter = end(set->map);
  return iter;
}

/*
  Bimap
*/

template<typename Key,typename Data>
bool BiMapIterator<Key,Data>::operator!=(BiMapIterator<Key,Data>& iter){
  bool res = (ptr == iter.ptr);
  return res;
}

template<typename Key,typename Data>
void BiMapIterator<Key,Data>::operator++(){
  ptr = ptr->listNext;
}

template<typename Key,typename Data>
Pair<Key,Data> BiMapIterator<Key,Data>::operator*(){
  Pair<Key,Data> res = {};
  res.first = ptr->key;
  res.second = ptr->data;
  return res;
}

template<typename Key,typename Data>
bool BiMap<Key,Data>::Insert(Key key,Data data){
  u64 keyHash = Hash(key) % bucketCount ;
  u64 dataHash = Hash(data) % bucketCount;
  
  BiMapNode<Key,Data>* lastKeyPtr = nullptr;
  for(BiMapNode<Key,Data>* ptr = keyBucket[keyHash];
      ptr;
      ptr = ptr->keyNext){
    
    if(ptr->key == key){
      return false;
    }
    
    lastKeyPtr = ptr;
  }

  BiMapNode<Key,Data>* lastDataPtr = nullptr;
  for(BiMapNode<Key,Data>* ptr = dataBucket[dataHash];
      ptr;
      ptr = ptr->dataNext){
    
    if(ptr->data == data){
      return false;
    }
    
    lastDataPtr = ptr;
  }

  BiMapNode<Key,Data>* node = PushStruct<BiMapNode<Key,Data>>(arena);
  node->key = key;
  node->data = data;

  if(lastKeyPtr){
    lastKeyPtr->keyNext = node;
  } else {
    keyBucket[keyHash] = node;
  }

  if(lastDataPtr){
    lastDataPtr->dataNext = node;
  } else {
    dataBucket[dataHash] = node;
  }

  if(!listHead){
    listHead = node;
    listTail = node;
  } else {
    listTail->listNext = node;
    listTail = node;
  }

  return true;
}

template<typename Key,typename Data>
Data* BiMap<Key,Data>::Get(Key key){
  u64 keyHash = Hash(key) % bucketCount ;

  BiMapNode<Key,Data>* ptr = keyBucket[keyHash];
  for(; ptr; ptr = ptr->keyNext){
    if(ptr->key == key){
      break;
    }
  }
  
  if(ptr){
    return &ptr->data;
  } else {
    return nullptr;
  }
}

template<typename Key,typename Data>
Key* BiMap<Key,Data>::GetReverse(Data data){
  u64 dataHash = Hash(data) % bucketCount ;

  BiMapNode<Key,Data>* ptr = dataBucket[dataHash];
  for(; ptr; ptr = ptr->dataNext){
    if(ptr->data == data){
      break;
    }
  }
  
  if(ptr){
    return &ptr->key;
  } else {
    return nullptr;
  }
}

template<typename Key,typename Data>
BiMap<Key,Data>* PushBiMap(Arena* arena,int bucketCount){
  BiMap<Key,Data>* res = PushStruct<BiMap<Key,Data>>(arena);
  res->arena = arena;
  res->bucketCount = bucketCount;
  res->dataBucket = PushArray<BiMapNode<Key,Data>*>(arena,bucketCount).data;
  res->keyBucket = PushArray<BiMapNode<Key,Data>*>(arena,bucketCount).data;
  
  return res;
}

template<typename Key,typename Data>
BiMapIterator<Key,Data> begin(BiMap<Key,Data>* map){
  BiMapIterator<Key,Data> res = {};
  res->ptr = map->listHead;
  return res;
}

template<typename Key,typename Data>
BiMapIterator<Key,Data> end(BiMap<Key,Data>* map){
  BiMapIterator<Key,Data> res = {};
  return res;
}

/*
  TrieSet
*/

template<typename Data>
bool TrieSetIterator<Data>::operator!=(TrieSetIterator<Data>& iter){
  return this->innerIter != iter.innerIter;
}

template<typename Data>
void TrieSetIterator<Data>::operator++(){
  ++this->innerIter;
}

template<typename Data>
Data TrieSetIterator<Data>::operator*(){
  return (*this->innerIter).first;
}
  
template<typename Data>
void TrieSet<Data>::Insert(Data data){
  this->map->Insert(data,0);
}

template<typename Data>
bool TrieSet<Data>::ExistsOrInsert(Data data){
  bool res = map->Exists(data);

  if(res){
    return true;
  } else {
    map->Insert(data,0);
  }

  return false;
}

template<typename Data>
bool TrieSet<Data>::Exists(Data data){
  bool res = map->Exists(data);
  return res;
}

template<typename Data>
TrieSet<Data>* PushTrieSet(Arena* arena){
  TrieSet<Data>* set = PushStruct<TrieSet<Data>>(arena);

  set->map = PushTrieMap<Data,int>(arena);

  return set;
}

template<typename Data>
TrieSetIterator<Data> begin(TrieSet<Data>* set){
  TrieSetIterator<Data> iter = {};
  iter.innerIter = begin(set->map);
  return iter;
}

template<typename Data>
TrieSetIterator<Data> end(TrieSet<Data>* set){
  TrieSetIterator<Data> iter = {};
  iter.innerIter = end(set->map);
  return iter;
}


template<typename T>
inline void Memset(T* buffer,T elem,int bufferSize){
   for(int i = 0; i < bufferSize; i++){
      buffer[i] = elem;
   }
}

template<typename T>
inline void Memset(Array<T> buffer,T elem){
   for(int i = 0; i < buffer.size; i++){
      buffer.data[i] = elem;
   }
}

template<typename T>
inline void Memcpy(T* dest,T* src,int numberElements){
   memcpy(dest,src,numberElements * sizeof(T));
}

template<typename T>
Array<T> Offset(Array<T> in,int amount){
  Array<T> res = in;
  if(amount < in.size){
    res.data += amount;
    res.size -= amount;
    return res;
  } else {
    return {};
  }
}

template<typename T>
inline void ReverseInPlace(Array<T>& arr){
  for(int i = 0; i < arr.size / 2; i++){
    SWAP(arr[i],arr[arr.size - 1 - i]);
  }
}

template<typename T>
bool Contains(Array<T> array,T toCheck){
   for(int i = 0; i < array.size; i++){
      if(array.data[i] == toCheck){
         return true;
      }
   }
   return false;
}

template<>
inline bool Contains(Array<String> array,String toCheck){
   for(int i = 0; i < array.size; i++){
      if(CompareString(array.data[i],toCheck)){
         return true;
      }
   }
   return false;
}

// ======================================
// Intrusive list operations

#define LL_Append(HEAD,TAIL,NEXT,NODE) \
  if((NODE) != nullptr) { \
  Assert(!TAIL || !TAIL->NEXT); \
  if((HEAD) == nullptr){ \
    HEAD = NODE; \
    TAIL = NODE; \
  } else if((NODE)) { \
    TAIL->NEXT = NODE; \
  } \
  while(TAIL->NEXT){ TAIL = TAIL->NEXT;} \
  }

#define LL_PopFrontNoTail(HEAD,NEXT) \
  if(HEAD) HEAD = HEAD->NEXT

#define LL_PopFront(HEAD,TAIL,NEXT) \
  if((HEAD) != nullptr) HEAD = HEAD->NEXT; \
  if((HEAD) == nullptr){ TAIL = 0;}

#define LL_PushNoTail(HEAD,NEXT,NODE) \
  NODE->NEXT = HEAD; \
  HEAD = NODE;

#define LL_Push(HEAD,TAIL,NEXT,NODE) \
  NODE->NEXT = HEAD; \
  HEAD = NODE; \
  if(!TAIL) {TAIL = HEAD;}

// NOTE: Care when using this, cannot depend on node and prev for loop conditions since this changes them.
//       Best way of using this is to store the values needed for loop conditions before calling this macro.
// TODO: Need to find a less bug prone way of doing this.
//       But until then, basically allocate a next and prev pointer before the loop.
//       Next is set immediatly every iteration with the next of the node
//       Prev is only set if the node is not removed.
#define LL_Remove(HEAD,TAIL,NEXT,PREV,NODE) \
  if((NODE) != nullptr) { \
    if(!PREV) { \
      Assert(NODE == HEAD); \
      HEAD = NODE->NEXT; \
      if(!HEAD){ \
        TAIL = HEAD; \
      } \
    } else { \
      PREV->NEXT = NODE->NEXT; \
      if(TAIL == NODE) TAIL = PREV; \
    } \
  }

#define LL_Find(HEAD,NEXT,RES,COND) \
  for(auto* it = HEAD; it; it = it->NEXT){ \
    if(COND){ \
      RES = it; \
      break; \
    } \
  }

#define LL_FindPrev(HEAD,NEXT,RES,PREV,COND) \
  for(auto* it = HEAD; it; PREV = it,it = it->NEXT){ \
    if(COND){ \
      RES = it; \
      break; \
    } \
  }

#define LL_Count(HEAD,NEXT,VAR) \
  for(auto* it = HEAD; it; it = it->NEXT){ \
    VAR += 1; \
  }

#define DLL_Append(HEAD,TAIL,NEXT,PREV,NODE) \
  if((NODE) != nullptr) { \
  Assert(!(NODE)->PREV); \
  Assert(!TAIL || !TAIL->NEXT); \
  if(HEAD == nullptr){ \
    HEAD = NODE; \
    TAIL = NODE; \
  } else if((NODE) != nullptr) { \
    TAIL->NEXT = NODE; \
    (NODE)->PREV = TAIL; \
  } \
  while(TAIL->NEXT) TAIL = TAIL->NEXT; \
  }

#define DLL_Remove(HEAD,TAIL,NEXT,PREV,NODE) \
  if((NODE) != nullptr){ \
    Assert(HEAD && TAIL); \
    auto _prev = (NODE)->PREV; \
    auto _next = (NODE)->NEXT; \
    if(_prev){ \
      _prev->NEXT = _next; \
    } else { \
      HEAD = _next; \
    } \
    if(_next){ \
      _next->PREV = _prev; \
    } else { \
      TAIL = _prev; \
    } \
    if(NODE) (NODE)->NEXT = 0; \
    if(NODE) (NODE)->PREV = 0; \
  }

#define FIFO_Push(HEAD,TAIL,NEXT,PREV,NODE) \
  DLL_Append(HEAD,TAIL,NEXT,PREV,NODE)

#define FIFO_Pop(HEAD,TAIL,NEXT,PREV) \
  { \
    auto _node = TAIL; \
    DLL_Remove(HEAD,TAIL,NEXT,PREV,_node) \
  }
