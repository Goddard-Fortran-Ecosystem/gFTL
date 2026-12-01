module CopyIntegerDeque_mod
#define T __INTEGER
#define Deque IntegerDeque
#define DequeIterator IntegerDequeIterator
#define DequeRIterator IntegerDequeRIterator
#include "deque/template.inc"
#undef DequeRIterator
#undef DequeIterator
#undef Deque
#undef T
end module CopyIntegerDeque_mod

module CopyIntegerQueue_mod
#define T __INTEGER
#define Queue IntegerQueue
#include "queue/template.inc"
#undef Queue
#undef T
end module CopyIntegerQueue_mod

module CopyIntegerStack_mod
#define T __INTEGER
#define Stack IntegerStack
#include "stack/template.inc"
#undef Stack
#undef T
end module CopyIntegerStack_mod
