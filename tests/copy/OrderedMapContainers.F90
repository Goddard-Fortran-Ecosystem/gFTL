module CopyStringIntegerOrderedMap_mod
#define Key __CHARACTER_DEFERRED
#define T __INTEGER
#define OrderedMap StringIntegerOrderedMap
#define OrderedMapIterator StringIntegerOrderedMapIterator
#define Pair StringIntegerOrderedPair
#include "ordered_map/template.inc"
#undef Pair
#undef OrderedMapIterator
#undef OrderedMap
#undef T
#undef Key
end module CopyStringIntegerOrderedMap_mod

module CopyOrderedMapHolder_mod
   use CopyStringIntegerOrderedMap_mod
   implicit none
   private

   public :: OMapHolder

   type :: OMapHolder
      type(StringIntegerOrderedMap) :: m
   end type OMapHolder

end module CopyOrderedMapHolder_mod

! Map of OrderedMap of Map, to copy nested trees in one statement.
module CopyInnerMap_mod
#define Key __INTEGER
#define T __INTEGER
#define Map InnerMap
#define MapIterator InnerMapIterator
#define Pair InnerPair
#include "map/template.inc"
#undef Pair
#undef MapIterator
#undef Map
#undef T
#undef Key
end module CopyInnerMap_mod

module CopyMiddleOrderedMap_mod
   use CopyInnerMap_mod
#define Key __CHARACTER_DEFERRED
#define T InnerMap
#define OrderedMap MiddleOrderedMap
#define OrderedMapIterator MiddleOrderedMapIterator
#define Pair MiddlePair
#include "ordered_map/template.inc"
#undef Pair
#undef OrderedMapIterator
#undef OrderedMap
#undef T
#undef Key
end module CopyMiddleOrderedMap_mod

module CopyOuterMap_mod
   use CopyMiddleOrderedMap_mod
#define Key __INTEGER
#define T MiddleOrderedMap
#define Map OuterMap
#define MapIterator OuterMapIterator
#define Pair OuterPair
#include "map/template.inc"
#undef Pair
#undef MapIterator
#undef Map
#undef T
#undef Key
end module CopyOuterMap_mod
