[<AutoOpen>]
module Hacn.Types

open Fable.React

type Disposer = unit -> unit
and SetResult<'returnType> = 'returnType -> unit
and OperationSideEffects<'props, 'returnType> = {
  Element: ReactElement option
  Effect: (unit -> Disposer option) option
  LayoutEffect: (unit -> Disposer option) option
  Hook: ('props -> 'returnType option) option
}
and ExecutionSideEffects<'props> = {
  Element: ReactElement option
  Effect: (unit -> Disposer option) option
  LayoutEffect: (unit -> Disposer option) option
  Hook: ('props -> ExecutionResult<'props> option) option
}
and OperationSideEffectsFunction<'props, 'returnType> = SetResult<'returnType> -> OperationSideEffects<'props, 'returnType>
and OperationResult<'props, 'returnType> =
  | OperationWait of OperationSideEffectsFunction<'props, 'returnType>
  | OperationContinue of (OperationSideEffectsFunction<'props, 'returnType>) * 'returnType
and SetNext<'props> = ('props -> ExecutionResult<'props>) -> unit
and ExecutionResult<'props> = {
  OperationsToBind: (SetNext<'props> -> ExecutionSideEffects<'props>) list
  Ended: bool
}
// and ExecutionContents = {
//   Execute: obj -> ExecutionResult
// }
and Builder<'props, 'returnType> =
  | Delay of (unit -> Builder<'props, 'returnType>)
  | Operation of ('props -> OperationResult<'props, 'returnType>)
  | Execution of ('props -> ExecutionResult<'props>)
  | Return of 'returnType
  | End