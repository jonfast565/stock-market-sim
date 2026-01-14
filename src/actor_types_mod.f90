module actor_types_mod
   implicit none
   private
   public :: ACTOR_CLASS_RETAIL, ACTOR_CLASS_INSTITUTIONAL, ACTOR_CLASS_HFT
   public :: STRATEGY_FLOW, STRATEGY_HFT, STRATEGY_LIQUIDITY, STRATEGY_COUNT

   integer, parameter :: ACTOR_CLASS_RETAIL = 1
   integer, parameter :: ACTOR_CLASS_INSTITUTIONAL = 2
   integer, parameter :: ACTOR_CLASS_HFT = 3

   integer, parameter :: STRATEGY_FLOW = 1
   integer, parameter :: STRATEGY_HFT = 2
   integer, parameter :: STRATEGY_LIQUIDITY = 3
   integer, parameter :: STRATEGY_COUNT = 3
end module actor_types_mod
