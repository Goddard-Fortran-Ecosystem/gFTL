module CopyIntegerSet_mod
#define T __INTEGER
#define Set IntegerSet
#define SetIterator IntegerSetIterator
#include "set/template.inc"
#undef SetIterator
#undef Set
#undef T
end module CopyIntegerSet_mod

module CopyIntegerMap_mod
#define Key __INTEGER
#define T __INTEGER
#define Map IntegerMap
#define MapIterator IntegerMapIterator
#define Pair IntegerPair
#include "map/template.inc"
#undef Pair
#undef MapIterator
#undef Map
#undef T
#undef Key
end module CopyIntegerMap_mod

module CopySetVector_mod
   use CopyIntegerSet_mod
#define T IntegerSet
#define Vector SetVector
#define VectorIterator SetVectorIterator
#include "vector/template.inc"
#undef VectorIterator
#undef Vector
#undef T
end module CopySetVector_mod

module CopyHolder_mod
   use CopyIntegerSet_mod
   use CopyIntegerMap_mod
   use CopySetVector_mod
   implicit none
   private

   public :: Holder
   public :: make_holder
   public :: make_holder_array

   ! A type with no defined assignment of its own, so some compilers
   ! copy its containers without calling their defined assignment.
   type :: Holder
      type(IntegerSet) :: s
      type(IntegerMap) :: m
      type(SetVector) :: v
   end type Holder

contains

   function make_holder(n) result(h)
      type(Holder) :: h
      integer, intent(in) :: n

      type(IntegerSet) :: tmp
      integer :: i

      do i = 1, n
         call h%s%insert(i)
         call h%m%insert(i, 10*i)
         call tmp%insert(i)
      end do
      call h%v%push_back(tmp)

   end function make_holder

   function make_holder_array(n) result(h)
      type(Holder) :: h(1)
      integer, intent(in) :: n

      call fill(h(1), n)

   end function make_holder_array

   ! Builds in place, so the function result is valid on every compiler.
   subroutine fill(h, n)
      type(Holder), intent(inout) :: h
      integer, intent(in) :: n

      type(IntegerSet), pointer :: p
      integer :: i

      call h%v%resize(1)
      p => h%v%of(1)
      do i = 1, n
         call h%s%insert(i)
         call h%m%insert(i, 10*i)
         call p%insert(i)
      end do

   end subroutine fill

end module CopyHolder_mod

module CopyValue_mod
   implicit none
   private

   public :: AbstractValue
   public :: IntValue

   type, abstract :: AbstractValue
   end type AbstractValue

   type, extends(AbstractValue) :: IntValue
      integer :: i = 0
   end type IntValue

end module CopyValue_mod

module CopyStringSet_mod
#define T __CHARACTER_DEFERRED
#define Set StringSet
#define SetIterator StringSetIterator
#include "set/template.inc"
#undef SetIterator
#undef Set
#undef T
end module CopyStringSet_mod

module CopyStringValueMap_mod
   use CopyValue_mod
#define Key __CHARACTER_DEFERRED
#define T AbstractValue
#define T_polymorphic
#define Map StringValueMap
#define MapIterator StringValueMapIterator
#define Pair StringValuePair
#include "map/template.inc"
#undef Pair
#undef MapIterator
#undef Map
#undef T_polymorphic
#undef T
#undef Key
end module CopyStringValueMap_mod
