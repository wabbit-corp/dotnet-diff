namespace DotNetDiff

open System

type ComparisonOptions =
  { BeforePath: string
    AfterPath: string
    OutputPath: string option
    PublicOnly: bool
    MaxImprovementPasses: int
    AllowLoadErrors: bool }

type ResourceModel =
  { Id: string
    Name: string
    ResourceKind: string
    Size: int64 option
    Sha256: string option }

type MemberModel =
  { Id: string
    ExactKey: string
    ShapeKey: string
    Kind: string
    Name: string
    DisplayName: string
    DeclaringTypeId: string
    DeclaringTypeName: string
    Signature: string
    SignatureShape: string
    ReturnType: string option
    ParameterTypes: string list
    ParameterDescriptors: string list
    ParameterNames: string list
    ParameterAttributeDescriptors: string list list
    GenericParameterDescriptors: string list
    GenericArity: int
    ValueType: string option
    ReturnDescriptor: string option
    ReturnAttributeDescriptors: string list
    Visibility: string
    IsStatic: bool
    IsAbstract: bool
    IsVirtual: bool
    IsConst: bool
    IsReadOnly: bool
    ConstantValue: string option
    IsExtensionMethod: bool
    GetterVisibility: string option
    SetterVisibility: string option
    AdderVisibility: string option
    RemoverVisibility: string option
    InvokerVisibility: string option
    GetterContract: string option
    SetterContract: string option
    AdderContract: string option
    RemoverContract: string option
    InvokerContract: string option
    Attributes: string list }

type TypeModel =
  { Id: string
    FullName: string
    Name: string
    Namespace: string
    DeclaringTypeId: string option
    Kind: string
    GenericArity: int
    GenericParameterDescriptors: string list
    Visibility: string
    IsAbstract: bool
    IsSealed: bool
    IsReadOnly: bool
    IsByRefLike: bool
    EnumUnderlyingType: string option
    BaseType: string option
    InterfaceNames: string list
    Attributes: string list
    MemberFingerprints: string list
    Members: MemberModel list }

type AssemblyModel =
  { Id: string
    Name: string
    FileName: string
    RelativePath: string
    FullPath: string
    Version: string option
    Attributes: string list
    TypeFingerprints: string list
    Types: TypeModel list
    Resources: ResourceModel list }

type PairMatch<'T> =
  { Before: 'T
    After: 'T
    Score: float
    IsExact: bool }

type MatchResult<'T> =
  { Pairs: PairMatch<'T> list
    UnmatchedBefore: 'T list
    UnmatchedAfter: 'T list }

type ChangeDetail =
  { Field: string
    Before: string option
    After: string option
    Added: string list
    Removed: string list }

type PrimitiveOperation =
  { Scope: string
    Operation: string
    EntityKind: string
    BeforeId: string option
    AfterId: string option
    BeforeDisplay: string option
    AfterDisplay: string option
    BeforeContainer: string option
    AfterContainer: string option
    MatchScore: float option
    Changes: ChangeDetail list }

type AssemblyDiff =
  { BeforeAssembly: AssemblyModel option
    AfterAssembly: AssemblyModel option
    MatchScore: float option
    Operations: PrimitiveOperation list
    ResourceOperations: PrimitiveOperation list
    TypeOperations: PrimitiveOperation list
    MemberOperations: PrimitiveOperation list }

type DiffReport =
  { BeforeRoot: string
    AfterRoot: string
    CreatedUtc: DateTimeOffset
    PublicOnly: bool
    LoadErrors: string list
    Assemblies: AssemblyDiff list }

[<CLIMutable>]
type ChangeDetailDto =
  { Field: string
    Before: string
    After: string
    Added: string array
    Removed: string array }

[<CLIMutable>]
type PrimitiveOperationDto =
  { Scope: string
    Operation: string
    EntityKind: string
    Id: string
    Display: string
    Container: string
    BeforeId: string
    AfterId: string
    BeforeDisplay: string
    AfterDisplay: string
    BeforeContainer: string
    AfterContainer: string
    MatchScore: Nullable<float>
    Changes: ChangeDetailDto array }

[<CLIMutable>]
type AssemblyDiffDto =
  { BeforePath: string
    AfterPath: string
    BeforeName: string
    AfterName: string
    MatchScore: Nullable<float>
    Operations: PrimitiveOperationDto array
    ResourceOperations: PrimitiveOperationDto array
    TypeOperations: PrimitiveOperationDto array
    MemberOperations: PrimitiveOperationDto array }

[<CLIMutable>]
type DiffSummaryDto =
  { Semantics: string
    DirectAssemblyOperations: int
    DirectResourceOperations: int
    DirectTypeOperations: int
    DirectMemberOperations: int
    DirectAddOperations: int
    DirectRemoveOperations: int
    DirectRenameOperations: int
    DirectMoveOperations: int
    DirectModifyOperations: int
    TransitiveAddedAssemblies: int
    TransitiveAddedResources: int
    TransitiveAddedTypes: int
    TransitiveAddedMembers: int
    TransitiveRemovedAssemblies: int
    TransitiveRemovedResources: int
    TransitiveRemovedTypes: int
    TransitiveRemovedMembers: int }

[<CLIMutable>]
type DiffReportDto =
  { BeforeRoot: string
    AfterRoot: string
    CreatedUtc: string
    PublicOnly: bool
    LoadErrors: string array
    Summary: DiffSummaryDto
    Assemblies: AssemblyDiffDto array }

module Dto =
  let private stringOrNull = function
    | Some value -> value
    | None -> null

  let private nullableFloat = function
    | Some value -> Nullable value
    | None -> Nullable()

  let private collapsePair beforeValue afterValue =
    match beforeValue, afterValue with
    | Some beforeText, Some afterText when beforeText = afterText -> Some beforeText, None, None
    | _ -> None, beforeValue, afterValue

  let private toChangeDetailDto (detail: ChangeDetail) =
    { Field = detail.Field
      Before = stringOrNull detail.Before
      After = stringOrNull detail.After
      Added = if detail.Added.IsEmpty then null else detail.Added |> List.toArray
      Removed = if detail.Removed.IsEmpty then null else detail.Removed |> List.toArray }

  let private toOperationDto (operation: PrimitiveOperation) =
    let sharedId, beforeId, afterId = collapsePair operation.BeforeId operation.AfterId
    let sharedDisplay, beforeDisplay, afterDisplay = collapsePair operation.BeforeDisplay operation.AfterDisplay
    let sharedContainer, beforeContainer, afterContainer = collapsePair operation.BeforeContainer operation.AfterContainer

    { Scope = operation.Scope
      Operation = operation.Operation
      EntityKind = operation.EntityKind
      Id = stringOrNull sharedId
      Display = stringOrNull sharedDisplay
      Container = stringOrNull sharedContainer
      BeforeId = stringOrNull beforeId
      AfterId = stringOrNull afterId
      BeforeDisplay = stringOrNull beforeDisplay
      AfterDisplay = stringOrNull afterDisplay
      BeforeContainer = stringOrNull beforeContainer
      AfterContainer = stringOrNull afterContainer
      MatchScore = nullableFloat operation.MatchScore
      Changes = if operation.Changes.IsEmpty then null else operation.Changes |> List.map toChangeDetailDto |> List.toArray }

  let private summarizeOperations (assemblies: AssemblyDiff list) =
    let memberCount (types: TypeModel list) =
      types |> List.sumBy (fun typeDef -> typeDef.Members.Length)

    let assemblyTypeMap (assemblyOpt: AssemblyModel option) =
      assemblyOpt
      |> Option.map (fun assembly ->
        assembly.Types
        |> List.map (fun typeDef -> typeDef.Id, typeDef)
        |> Map.ofList)
      |> Option.defaultValue Map.empty

    let allOperations =
      assemblies
      |> List.collect (fun assembly ->
        assembly.Operations
        @ assembly.ResourceOperations
        @ assembly.TypeOperations
        @ assembly.MemberOperations)

    let transitiveCounts =
      assemblies
      |> List.fold
        (fun
           (addedAssemblies, addedResources, addedTypes, addedMembers, removedAssemblies, removedResources, removedTypes, removedMembers)
           assemblyDiff ->
          match assemblyDiff.BeforeAssembly, assemblyDiff.AfterAssembly with
          | None, Some afterAssembly ->
              ( addedAssemblies + 1,
                addedResources + afterAssembly.Resources.Length,
                addedTypes + afterAssembly.Types.Length,
                addedMembers + memberCount afterAssembly.Types,
                removedAssemblies,
                removedResources,
                removedTypes,
                removedMembers )
          | Some beforeAssembly, None ->
              ( addedAssemblies,
                addedResources,
                addedTypes,
                addedMembers,
                removedAssemblies + 1,
                removedResources + beforeAssembly.Resources.Length,
                removedTypes + beforeAssembly.Types.Length,
                removedMembers + memberCount beforeAssembly.Types )
          | Some beforeAssembly, Some afterAssembly ->
              let beforeTypesById = assemblyTypeMap (Some beforeAssembly)
              let afterTypesById = assemblyTypeMap (Some afterAssembly)

              let addedResourceCount =
                assemblyDiff.ResourceOperations
                |> List.sumBy (fun operation -> if operation.Operation = "add" then 1 else 0)

              let removedResourceCount =
                assemblyDiff.ResourceOperations
                |> List.sumBy (fun operation -> if operation.Operation = "remove" then 1 else 0)

              let addedTypeCount, addedMemberCount =
                assemblyDiff.TypeOperations
                |> List.fold
                  (fun (typeCount, memberCountTotal) operation ->
                    if operation.Operation = "add" then
                      match operation.AfterId |> Option.bind (fun typeId -> Map.tryFind typeId afterTypesById) with
                      | Some typeDef -> typeCount + 1, memberCountTotal + typeDef.Members.Length
                      | None -> typeCount + 1, memberCountTotal
                    else
                      typeCount, memberCountTotal)
                  (0, 0)

              let removedTypeCount, removedMemberCount =
                assemblyDiff.TypeOperations
                |> List.fold
                  (fun (typeCount, memberCountTotal) operation ->
                    if operation.Operation = "remove" then
                      match operation.BeforeId |> Option.bind (fun typeId -> Map.tryFind typeId beforeTypesById) with
                      | Some typeDef -> typeCount + 1, memberCountTotal + typeDef.Members.Length
                      | None -> typeCount + 1, memberCountTotal
                    else
                      typeCount, memberCountTotal)
                  (0, 0)

              let addedDirectMemberCount =
                assemblyDiff.MemberOperations
                |> List.sumBy (fun operation -> if operation.Operation = "add" then 1 else 0)

              let removedDirectMemberCount =
                assemblyDiff.MemberOperations
                |> List.sumBy (fun operation -> if operation.Operation = "remove" then 1 else 0)

              ( addedAssemblies,
                addedResources + addedResourceCount,
                addedTypes + addedTypeCount,
                addedMembers + addedMemberCount + addedDirectMemberCount,
                removedAssemblies,
                removedResources + removedResourceCount,
                removedTypes + removedTypeCount,
                removedMembers + removedMemberCount + removedDirectMemberCount )
          | None, None ->
              ( addedAssemblies,
                addedResources,
                addedTypes,
                addedMembers,
                removedAssemblies,
                removedResources,
                removedTypes,
                removedMembers ))
        (0, 0, 0, 0, 0, 0, 0, 0)

    let
      ( transitiveAddedAssemblies,
        transitiveAddedResources,
        transitiveAddedTypes,
        transitiveAddedMembers,
        transitiveRemovedAssemblies,
        transitiveRemovedResources,
        transitiveRemovedTypes,
        transitiveRemovedMembers )
      =
      transitiveCounts

    { Semantics = "direct_non_recursive_operation_counts plus transitive_add_remove_entity_counts"
      DirectAssemblyOperations = assemblies |> List.sumBy (fun assembly -> assembly.Operations.Length)
      DirectResourceOperations = assemblies |> List.sumBy (fun assembly -> assembly.ResourceOperations.Length)
      DirectTypeOperations = assemblies |> List.sumBy (fun assembly -> assembly.TypeOperations.Length)
      DirectMemberOperations = assemblies |> List.sumBy (fun assembly -> assembly.MemberOperations.Length)
      DirectAddOperations = allOperations |> List.filter (fun op -> op.Operation = "add") |> List.length
      DirectRemoveOperations = allOperations |> List.filter (fun op -> op.Operation = "remove") |> List.length
      DirectRenameOperations = allOperations |> List.filter (fun op -> op.Operation = "rename") |> List.length
      DirectMoveOperations = allOperations |> List.filter (fun op -> op.Operation = "move") |> List.length
      DirectModifyOperations = allOperations |> List.filter (fun op -> op.Operation = "modify") |> List.length
      TransitiveAddedAssemblies = transitiveAddedAssemblies
      TransitiveAddedResources = transitiveAddedResources
      TransitiveAddedTypes = transitiveAddedTypes
      TransitiveAddedMembers = transitiveAddedMembers
      TransitiveRemovedAssemblies = transitiveRemovedAssemblies
      TransitiveRemovedResources = transitiveRemovedResources
      TransitiveRemovedTypes = transitiveRemovedTypes
      TransitiveRemovedMembers = transitiveRemovedMembers }

  let toReportDto (report: DiffReport) =
    { BeforeRoot = report.BeforeRoot
      AfterRoot = report.AfterRoot
      CreatedUtc = report.CreatedUtc.ToString("O")
      PublicOnly = report.PublicOnly
      LoadErrors = report.LoadErrors |> List.toArray
      Summary = summarizeOperations report.Assemblies
      Assemblies =
        report.Assemblies
        |> List.map (fun assembly ->
          { BeforePath = assembly.BeforeAssembly |> Option.map (fun item -> item.FullPath) |> stringOrNull
            AfterPath = assembly.AfterAssembly |> Option.map (fun item -> item.FullPath) |> stringOrNull
            BeforeName = assembly.BeforeAssembly |> Option.map (fun item -> item.Name) |> stringOrNull
            AfterName = assembly.AfterAssembly |> Option.map (fun item -> item.Name) |> stringOrNull
            MatchScore = nullableFloat assembly.MatchScore
            Operations = assembly.Operations |> List.map toOperationDto |> List.toArray
            ResourceOperations = assembly.ResourceOperations |> List.map toOperationDto |> List.toArray
            TypeOperations = assembly.TypeOperations |> List.map toOperationDto |> List.toArray
            MemberOperations = assembly.MemberOperations |> List.map toOperationDto |> List.toArray })
        |> List.toArray }
