//
// This file is a single header VCD library
// Define VCD_LIB_IMPL before including the header file inside a compilation unit.
// Something like:
//
// ...
// #define VCD_LIB_IMPL
// #include "vcdLib.h"
//

#ifndef VCD_LIB_INCLUDED
#define VCD_LIB_INCLUDED

enum VCD_ParserState{
  VCD_ParserState_WAITING_FOR_HEADER,
  
};

typedef struct VCD_ParserRequestTag VCD_ParserRequest;
struct VCD_ParserRequest{
  
};

typedef struct VCD_ParserTag VCD_Parser;
struct VCD_ParserTag{

};

VCD_ParserRequest VCD_Parser_GetRequest(VCD_Parser* parser);

void VCD_Consume(VCD_Parser* parser,void* memory,ssize_t memorySize,void* content,ssize_t contentSize);

#endif

#ifdef VCD_LIB_IMPL

#endif

#ifdef VCD_TEST_IMPL

// Compile with '  gcc -DVCD_LIB_IMPL -DVCD_TEST_IMPL -x c vcdLib.h  '
// To run the test

#include <stdlib.h>
#include <stdio.h>

#include <sys/types.h>
#include <sys/stat.h>
#include <fcntl.h>

int main(int argc,const char* argv[]){
  int file = open("test.vcd",O_RDONLY);
  if(file == -1){
    printf("Error opening file\n");
    return -1;
  }

  char buffer[4096];

  VCD_Parser parserInst = {};
  VCD_Parser* parser = &parserInst;
  int anyError = 0;

  while(VCD_ParserProcessing(parser)){
    VCD_ParserRequest req = VCD_Parser_GetRequest(parser);

    if(req.lastError){
      const char* error = VCD_StringFromError(req.lastError);
      printf("%s\n",error);
      anyError = 1;
      break;
    }

    void* allocMemory = 0;
    int memoryAllocated = 0;
    ssize_t contentRead = 0;

    if(req.minAmountToRead){
      ssize_t offset = req.readOffset;
      contentRead = read(file,buffer,4096);
      if(contentRead == -1){
        printf("Error reading file content\n");
        break;
      }

      //ssize_

      //ssize_t read(int fd, void *buf, size_t count);
    }
    if(req.minMemoryToAlloc){

    }

    VCD_Consume(parser,allocMemory,memoryAllocated,buffer,contentRead);
  }

  if(anyError){
    return -1;
  }

  return 0;
}
#endif


// ======================================
// OLD CODE, NOT WORTH CHECKING.

#if 0
#include "utils.hpp"

/*

Extremely independent vcd parser.

User responsible for providing memory and content when requested.
If used to iterate in a straighforward manner then content will also be
requested in a straighforward manner. 

*/

enum VCD_ErrorType{

};

struct VCD_Error{
  VCD_ErrorType type;
};

// TODO: So many options that we could put in here.
//       Of the top of my head:
//       - MIN_MEMORY - Tries to use the least amount of extra memory possible.
//       - FORWARD_ONLY - Not allowed to request previously sent content. 
//       - BufferSize - User defines how much internal buffering its done. (0 is an option, parser uses no internal buffer). This might be useful if the VCD data is already in memory (no copying done).
struct VCD_Options{
  u64 fileBufferSize;
};

static inline VCD_Options VCD_DefaultOptions = {.fileBufferSize = (8 * 1024)};

struct VCD_Parser{
  u8* dataBuffer;

  u64 timestamp;
};

enum VCD_Bit{
  VCD_Bit_0 = 0,
  VCD_Bit_1 = 1,
  VCD_Bit_X = 2,
  VCD_Bit_Z = 3
};

struct VCD_Value{
  u16 bitSize;
  // Followed by u8[bitSize/4] values. A 8 bit signal is 2 bytes in the format 33221100 77665544;
};

struct VCD_Var{
  //
};

struct VCD_Request{
  u64 minMemoryToAllocate;

  // 
  u64 minContentToProvide;
  u64 contentOffset;
};

struct VCD_Snapshot{

};

// ======================================
// Parser creation

void VCD_StartHeader(VCD_Parser* parser,VCD_Options options = VCD_DefaultOptions);
bool VCD_HeaderFinished(VCD_Parser* parser);

// ======================================
// Data comsuption

VCD_Request VCD_GetRequest(VCD_Parser* parser);

void VCD_GiveMemory(VCD_Parser* parser,void* mem,u64 amount);
u64 VCD_Consume(VCD_Parser* parser,void* data,u64 amount); // Returns amount consumed. Parser is not expected to need the amount of memory consumed in near term, altough possible depending on usage.

// ======================================
// Error retrieval

bool VCD_IsError(VCD_Parser* parser);
VCD_Error VCD_GetError(VCD_Parser* parser);

// ======================================
// Info retrieval

Array<VCD_Var> VCD_GetVarInfo(VCD_Parser* parser,Arena* out);

// ======================================
// Snapshots

u64 VCD_GetSnapshotSizeInBytes(VCD_Parser* parser);
void VCD_TakeSnapshot(VCD_Parser* parser,VCD_Snapshot* snapBuffer);

Array<u32> VCD_GetAllChangedIndexes(VCD_Snapshot* snap,Arena* out);

u64 VCD_GetTimestamp(VCD_Parser* parser);
u64 VCD_GetTimestamp(VCD_Snapshot* parser);

VCD_Value* VCD_GetValue(VCD_Snapshot* snap,u32 index);

// ======================================
// State management

bool VCD_Done(VCD_Parser* parser);
void VCD_StartAdvance(VCD_Parser* parser);
bool VCD_AdvanceFinished(VCD_Parser* parser);

void VCD_Rollback(VCD_Parser* parser,VCD_Snapshot* snap);
#endif
