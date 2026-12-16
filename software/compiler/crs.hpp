#pragma once

// TODO: Currently empty since we probably do not need a more powerful way of doing CSR, the
//       current code is fine for now
#if 0

struct CSR_Builder{


};

struct CSR_Register{
  String readName;
  String writeName;
  int address;
  SYM_Expr size;
};

struct CSR_Info{

};

CSR_Builder* CSR_Start(int dataWidth,Arena* out);
CSR_Info* CSR_End(Arena* out);

#endif
