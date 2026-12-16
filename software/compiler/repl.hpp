#include "utils.hpp"

/*

Over time we might want to move this into a command type architecture
but for now we are just trying stuff out and seeing how it plays out.

We already know that software needs to interact alot with Versat because of 
memory problems, but how much we can extract by having this approach is still 
unclear.

*/

struct FUDeclaration;

void REPL_Loop(FUDeclaration* topType);
