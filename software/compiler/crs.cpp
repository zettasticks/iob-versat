#include "crs.hpp"

#if 0


#if 0
CSR_Builder b;

CSR_Info info = CSR_Terminate(b,out);

Assert(info.valid);

VEmitter *m;

for(CSR_Register reg : info.regs){
  m->Reg(reg.readName,reg.size);
  m->Reg(reg.writeName,reg.size);
}

for(CSR_Register reg : info.regs){
  
}
#endif

#endif
