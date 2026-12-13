#pragma once

#include "utils.hpp"
#include "VerilogEmitter.hpp"

#include "verilogParsing_meta.hpp"

#include "parser.hpp"

enum VersatStage{
  VersatStage_COMPUTE, // The default is Compute
  VersatStage_READ,
  VersatStage_WRITE
};

struct Wire{
  String name;
  VersatStage stage;
  SYM_Expr sizeExpr;
};

inline u64 Hash(Wire w){
  u64 res = Hash(w.name);
  return res;
}
inline bool operator==(Wire lhs,Wire rhs){
  bool res = (lhs.name == rhs.name);
  return res;
}
inline bool Equal(Wire lhs,Wire rhs){
  return (lhs == rhs);
}

struct V_Node{
  V_NodeType type;

  union{
    V_Node* first;
    V_Node* next;
  };
  union{
    V_Node* second;
    V_Node* childs;
  };

  V_Node* attributes;

  Token token;
};

// ======================================
// Constants

static readonly V_Node V_Node_0 = {.type = V_NodeType_LITERAL,.first = 0,.second = 0,.attributes = 0,.token = {.type = TokenType_NUMBER,.val = "0"}};
static readonly V_Node V_Node_Range0 = {.type = V_NodeType_RANGE,.first = &V_Node_0,.second = &V_Node_0,.attributes = 0,.token = {}};

enum V_NumberType{
  V_NumberType_NIL,
  V_NumberType_DECIMAL,
  V_NumberType_REAL,
  V_NumberType_BINARY,
  V_NumberType_OCTO,
  V_NumberType_HEXADECIMAL
};

struct V_ParsedNumber{
  V_NumberType type;
  b32 anyError;

  // NOTE: If sized then number is given as binary if the parsing function is called with an Arena
  b32 isSized;
  u32 bitsizeGiven;
  
  b32 isSigned;

  f64 realNumber;
  u64 decimalNumber;
  
  u32 bytesParsed;
  String asBinary; // NOTE: Only what user gives (Ex: 10'b0 would have bitsize of 10, and asBinary of "0").
};

struct V_ParseResult{
  V_Node* node;
  Array<String> errors;
};

struct V_SymConvResult{
  SYM_Expr res;
  bool error;
};

// ======================================
// Type

bool V_IsPort(V_NodeType type);

// ======================================
// Helpers

V_Node* V_MakeNode(Arena* out,V_NodeType type,Token token = {},V_Node* childs = {});

// ======================================
// Tokenizer Helpers

V_ParsedNumber V_ParseNumber(const char* start,const char* end,Arena* out = nullptr);

// ======================================
// Parsing Helpers

V_Node* V_ParseExpressionInternal(Parser* parser,Arena* out,int bindingPower);
V_Node* V_ParseExpression(Parser* parser,Arena* out);
V_Node* V_ParseOptionalAttributeList(Parser* parser,Arena* out);
void    V_ParseOptionalType(Parser* parser,Arena* out); // No return since we ignore this mostly
V_Node* V_ParseOptionalRange(Parser* parser,Arena* out);
V_Node* V_ParseParameterList(Parser* parser,Arena* out);
V_Node* V_ParsePortList(Parser* parser,Arena* out);

// ======================================
// Preprocessing

String  V_PreprocessVerilogFile(String content,Array<String> includeFilepaths,Arena* out);

// ======================================
// Parsing

V_ParseResult V_ParseVerilogFile(String content,Arena* out);

// ======================================
// Repr

String V_Repr(V_Node* top,Arena* out);

// ======================================
// Symbolic manipulation

V_SymConvResult V_ConvertToSym(V_Node* expr,Array<SYM_Pair> varValues);
