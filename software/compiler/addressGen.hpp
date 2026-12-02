#pragma once

#include "utils.hpp"
#include "memory.hpp"

#include "symbolic.hpp"
#include "parser.hpp"

#include "addressGen_meta.hpp"

struct CEmitter;
struct SpecExpression;
struct MathExpression;
struct Env;
struct CAST;

// TODO: We currently do not support loops that start at non zero values. The fix is simple, we can always shift loops from N..M to 0..(M-N) by adding more logic to the expression. Kinda not doing this for now since still have not found an example where this is needed.

// NOTE: Majority of the approach taken in relation to memory allocations and how much we mutate data is not final, we do not care about things like that currently. More important is to start making the code correct and producing the correct data and later we can rewrite the code to be better in this aspect if needed.

struct AddressGenForDef{
  Token loopVariable;
  MathExpression* startSym;
  MathExpression* endSym;
};


// nocheckin
struct SP_Node;
struct AddressGenForDef2{
  String loopVariable;
  SYM_Expr startSym;
  SYM_Expr endSym;
  SP_Node* startNode;
  SP_Node* endNode;
};

// TODO: Is there a point to separating the internal and external stuff at this point?
//       We could just store a single loop and only do the separating afterwards.
//       We would probably simplify a bunch of things
struct AddressAccess{
  String name;
  LoopLinearSum* internal;
  LoopLinearSum* external;

  SYM_Expr dutyDivExpr; // Any expression of the form (A/B) is broken up, this var saves B and the internal/external LoopLinearSum take the A part. For a non div expression this stores '1'.
  
  Array<String> loopVars;
};

struct InternalMemoryAccess{
  SYM_Expr periodExpression;
  SYM_Expr incrementExpression;

  SYM_Expr iterationExpression;
  SYM_Expr shiftExpression;

  SYM_Expr dutyExpression;

  SYM_Expr shiftWithoutRemovingIncrement; // Shift as if period did not change addr. Useful for current implementation of VRead/VWrites
};

struct CompiledAccess{
  Array<InternalMemoryAccess> internalAccess;
  SYM_Expr dutyDivExpression; // The actual value of the division (For expression on the form A/B, store B)
};

enum AddressGenType{
  AddressGenType_NIL = 0,
  AddressGenType_MEM  = 1,
  AddressGenType_READ = 2,
  AddressGenType_GEN  = 3
};

struct AddressGenInst{
  AddressGenType type;
  int loopsSupported;
};

struct AccessAndType{
  AddressAccess* access;
  AddressGenInst inst;

  // For mem type of accesses. TODO: Check if we actually want data here or not.
  int port;
  Direction dir;
};

enum CodeNodeType{
  CodeNodeType_EMPTY,
  CodeNodeType_IF,
  CodeNodeType_DECLARE,
  CodeNodeType_ASSIGN,
  CodeNodeType_COMMENT,
};

struct CodeNode{
  CodeNodeType type;

  String name;
  SYM_Expr expr;
  
  CodeNode* next;
  CodeNode* child;
};
CodeNode* PushCodeNode(Arena* out,CodeNodeType type,String name,SYM_Expr expr);

struct InstantiateOptions{
  AddressGenType type;

  // External access stuff
  String extVarName;

  // Mem stuff
  int memPort;
  Direction dir;
};

struct Simpler{
  String name;
  SYM_Expr actualExpr; // Always positive.
};

struct Simplifier{
  Arena* arena;
  int lastNameIndex;
  TrieMap<SYM_Expr,Simpler>* map;
};

SYM_Expr GetSimpler(Simplifier* sim,SYM_Expr expr);

struct InstantiateResult{
  Array<Pair<String,SYM_Expr>> stmts;
  bool moreLoopsThanPossible;
};

#if 1

// ======================================
// Representation

void   Repr(StringBuilder* builder,AddressAccess* access);
String PushRepr(Arena* out,AddressAccess* access);
void   Print(AddressAccess* access);

// ======================================
// Compilation 

AddressAccess* CompileAddressGen(Array<AddressGenForDef2> loops,SYM_Expr addr);

// ======================================
// Manipulation

AddressAccess* Copy(AddressAccess* in,Arena* out);
AddressAccess* ReplaceVariables(AddressAccess* in,TrieMap<String,SYM_Expr>* varReplace,Array<String> newInputVariableNames,Arena* out);

// ======================================
// Emission

CodeNode* EmitStatements(AccessAndType access,Simplifier* simple,Arena* out,InstantiateOptions options);

// Helpers ====================================================================



// ======================================
// LoopLinearSumTerm handling

SYM_Expr GetLoopSize(LoopLinearSumTerm def,bool removeOne = false);
String GetLoopSizeRepr(LoopLinearSumTerm def,Arena* out,bool removeOne);
SYM_Expr GetLoopHighestDecider(LoopLinearSumTerm* term);
SYM_Expr LoopMaximumValue(LoopLinearSumTerm term);
SYM_Expr EvaluateMaxLinearSumValue(LoopLinearSum* sum);
SYM_Expr GetLoopHighestDecider(LoopLinearSumTerm* term);

// ======================================
// Address gen conversion

AddressAccess* ConvertAccessTo1External(AddressAccess* access,Arena* out);
AddressAccess* ConvertAccessTo2External(AddressAccess* access,int biggestLoopIndex,Arena* out);

CompiledAccess CompileAccess(LoopLinearSum* access,SYM_Expr dutyDiv,Arena* out);
InstantiateResult InstantiateIndividualAssignments(AddressAccess* access,int maxLoops,InstantiateOptions options,Arena* out);

#endif

AddressAccess* CompileAddressGen2(Array<AddressGenForDef2> loops,SYM_Expr addrExpr);
