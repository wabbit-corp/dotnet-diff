namespace DotNetDiff

open System
open System.Collections.Generic

module Diff =
  open Matching

  type private TypeMemberDiff =
    { TypeOperations: PrimitiveOperation list
      MemberOperations: PrimitiveOperation list }

  type private TypeHierarchyMatch =
    { Pairs: PairMatch<TypeModel> list
      UnmatchedBefore: TypeModel list
      UnmatchedAfter: TypeModel list }

  let private makeOperation scope operation entityKind beforeId afterId beforeDisplay afterDisplay beforeContainer afterContainer score changes : PrimitiveOperation =
    { Scope = scope
      Operation = operation
      EntityKind = entityKind
      BeforeId = beforeId
      AfterId = afterId
      BeforeDisplay = beforeDisplay
      AfterDisplay = afterDisplay
      BeforeContainer = beforeContainer
      AfterContainer = afterContainer
      MatchScore = score
      Changes = changes }

  let private compareStrings (left: string) (right: string) =
    StringComparer.Ordinal.Compare(left, right)

  let private compareOptionStrings (left: string option) (right: string option) =
    match left, right with
    | None, None -> 0
    | None, Some _ -> -1
    | Some _, None -> 1
    | Some leftValue, Some rightValue -> compareStrings leftValue rightValue

  let rec private compareStringLists (left: string list) (right: string list) =
    match left, right with
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
    | leftHead :: leftTail, rightHead :: rightTail ->
        let headComparison = compareStrings leftHead rightHead

        if headComparison <> 0 then
          headComparison
        else
          compareStringLists leftTail rightTail

  let private compareChangeDetails (left: ChangeDetail) (right: ChangeDetail) =
    let fieldComparison = compareStrings left.Field right.Field

    if fieldComparison <> 0 then
      fieldComparison
    else
      let beforeComparison = compareOptionStrings left.Before right.Before

      if beforeComparison <> 0 then
        beforeComparison
      else
        let afterComparison = compareOptionStrings left.After right.After

        if afterComparison <> 0 then
          afterComparison
        else
          let addedComparison = compareStringLists left.Added right.Added

          if addedComparison <> 0 then
            addedComparison
          else
            compareStringLists left.Removed right.Removed

  let rec private compareChangeDetailLists (left: ChangeDetail list) (right: ChangeDetail list) =
    match left, right with
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
    | leftHead :: leftTail, rightHead :: rightTail ->
        let headComparison = compareChangeDetails leftHead rightHead

        if headComparison <> 0 then
          headComparison
        else
          compareChangeDetailLists leftTail rightTail

  let private operationRank operation =
    match operation with
    | "rename" -> 0
    | "move" -> 1
    | "modify" -> 2
    | "remove" -> 3
    | "add" -> 4
    | _ -> 5

  let private compareOperations (left: PrimitiveOperation) (right: PrimitiveOperation) =
    let primaryContainer (operation: PrimitiveOperation) =
      match operation.BeforeContainer with
      | Some _ as value -> value
      | None -> operation.AfterContainer

    let primaryDisplay (operation: PrimitiveOperation) =
      match operation.BeforeDisplay with
      | Some _ as value -> value
      | None -> operation.AfterDisplay

    let primaryId (operation: PrimitiveOperation) =
      match operation.BeforeId with
      | Some _ as value -> value
      | None -> operation.AfterId

    let scopeComparison = compareStrings left.Scope right.Scope

    if scopeComparison <> 0 then
      scopeComparison
    else
      let entityKindComparison = compareStrings left.EntityKind right.EntityKind

      if entityKindComparison <> 0 then
        entityKindComparison
      else
        let primaryContainerComparison = compareOptionStrings (primaryContainer left) (primaryContainer right)

        if primaryContainerComparison <> 0 then
          primaryContainerComparison
        else
          let primaryDisplayComparison = compareOptionStrings (primaryDisplay left) (primaryDisplay right)

          if primaryDisplayComparison <> 0 then
            primaryDisplayComparison
          else
            let primaryIdComparison = compareOptionStrings (primaryId left) (primaryId right)

            if primaryIdComparison <> 0 then
              primaryIdComparison
            else
              let operationComparison = compare (operationRank left.Operation) (operationRank right.Operation)

              if operationComparison <> 0 then
                operationComparison
              else
                let beforeContainerComparison = compareOptionStrings left.BeforeContainer right.BeforeContainer

                if beforeContainerComparison <> 0 then
                  beforeContainerComparison
                else
                  let afterContainerComparison = compareOptionStrings left.AfterContainer right.AfterContainer

                  if afterContainerComparison <> 0 then
                    afterContainerComparison
                  else
                    let beforeDisplayComparison = compareOptionStrings left.BeforeDisplay right.BeforeDisplay

                    if beforeDisplayComparison <> 0 then
                      beforeDisplayComparison
                    else
                      let afterDisplayComparison = compareOptionStrings left.AfterDisplay right.AfterDisplay

                      if afterDisplayComparison <> 0 then
                        afterDisplayComparison
                      else
                        let beforeIdComparison = compareOptionStrings left.BeforeId right.BeforeId

                        if beforeIdComparison <> 0 then
                          beforeIdComparison
                        else
                          let afterIdComparison = compareOptionStrings left.AfterId right.AfterId

                          if afterIdComparison <> 0 then
                            afterIdComparison
                          else
                            let scoreComparison = compare left.MatchScore right.MatchScore

                            if scoreComparison <> 0 then
                              scoreComparison
                            else
                              compareChangeDetailLists left.Changes right.Changes

  let private sortOperations operations =
    operations |> List.sortWith compareOperations

  let private compareAssemblyModels (left: AssemblyModel) (right: AssemblyModel) =
    let relativePathComparison = compareStrings left.RelativePath right.RelativePath

    if relativePathComparison <> 0 then
      relativePathComparison
    else
      let nameComparison = compareStrings left.Name right.Name

      if nameComparison <> 0 then
        nameComparison
      else
        compareStrings left.FullPath right.FullPath

  let private compareAssemblyDiffs (left: AssemblyDiff) (right: AssemblyDiff) =
    let relativePath (assemblyDiff: AssemblyDiff) =
      assemblyDiff.BeforeAssembly
      |> Option.map (fun assembly -> assembly.RelativePath)
      |> Option.orElseWith (fun () -> assemblyDiff.AfterAssembly |> Option.map (fun assembly -> assembly.RelativePath))

    let name (assemblyDiff: AssemblyDiff) =
      assemblyDiff.BeforeAssembly
      |> Option.map (fun assembly -> assembly.Name)
      |> Option.orElseWith (fun () -> assemblyDiff.AfterAssembly |> Option.map (fun assembly -> assembly.Name))

    let relativePathComparison = compareOptionStrings (relativePath left) (relativePath right)

    if relativePathComparison <> 0 then
      relativePathComparison
    else
      let nameComparison = compareOptionStrings (name left) (name right)

      if nameComparison <> 0 then
        nameComparison
      else
        let beforePathComparison =
          compareOptionStrings
            (left.BeforeAssembly |> Option.map (fun assembly -> assembly.FullPath))
            (right.BeforeAssembly |> Option.map (fun assembly -> assembly.FullPath))

        if beforePathComparison <> 0 then
          beforePathComparison
        else
          compareOptionStrings
            (left.AfterAssembly |> Option.map (fun assembly -> assembly.FullPath))
            (right.AfterAssembly |> Option.map (fun assembly -> assembly.FullPath))

  let private scalarChange (field: string) (beforeValue: string) (afterValue: string) : ChangeDetail list =
    if beforeValue = afterValue then
      []
    else
      [ ({ Field = field
           Before = Some beforeValue
           After = Some afterValue
           Added = []
           Removed = [] }: ChangeDetail) ]

  let private optionalScalarChange (field: string) (beforeValue: string option) (afterValue: string option) : ChangeDetail list =
    if beforeValue = afterValue then
      []
    else
      [ ({ Field = field
           Before = beforeValue
           After = afterValue
           Added = []
           Removed = [] }: ChangeDetail) ]

  let private boolChange (field: string) (beforeValue: bool) (afterValue: bool) : ChangeDetail list =
    scalarChange field (string beforeValue) (string afterValue)

  let private intChange (field: string) (beforeValue: int) (afterValue: int) : ChangeDetail list =
    scalarChange field (string beforeValue) (string afterValue)

  let private setChange (field: string) (beforeItems: string list) (afterItems: string list) : ChangeDetail list =
    let beforeSet = beforeItems |> Set.ofList
    let afterSet = afterItems |> Set.ofList

    if beforeSet = afterSet then
      []
    else
      [ ({ Field = field
           Before = None
           After = None
           Added = Set.difference afterSet beforeSet |> Set.toList |> List.sort
           Removed = Set.difference beforeSet afterSet |> Set.toList |> List.sort }: ChangeDetail) ]

  let private orderedListChange (field: string) (beforeItems: string list) (afterItems: string list) : ChangeDetail list =
    if beforeItems = afterItems then
      []
    else
      let flatten (items: string list) =
        if items.IsEmpty then
          None
        else
          Some(String.concat " | " items)

      [ ({ Field = field
           Before = flatten beforeItems
           After = flatten afterItems
           Added = []
           Removed = [] }: ChangeDetail) ]

  let private nestedOrderedListChange (field: string) (beforeItems: string list list) (afterItems: string list list) : ChangeDetail list =
    let flatten items =
      items
      |> List.map (fun values -> String.concat "; " values)

    orderedListChange field (flatten beforeItems) (flatten afterItems)

  let private exactStringScore left right =
    if String.Equals(left, right, StringComparison.Ordinal) then 1.0 else 0.0

  let private optionScore left right =
    match left, right with
    | Some leftValue, Some rightValue -> exactStringScore leftValue rightValue
    | None, None -> 1.0
    | _ -> 0.0

  let private boolScore left right = if left = right then 1.0 else 0.0

  let private countSimilarity left right =
    let maximum = max left right

    if maximum = 0 then
      1.0
    else
      1.0 - float (abs (left - right)) / float maximum

  let private anchorItems
    (getId: 'T -> string)
    (exactKeys: ('T -> string option) list)
    (beforeItems: 'T list)
    (afterItems: 'T list)
    : MatchResult<'T>
    =
    Matching.matchItems getId exactKeys (fun _ _ -> None) 2.0 0 beforeItems afterItems

  let private candidateItems
    (getId: 'T -> string)
    (score: 'T -> 'T -> float option)
    (threshold: float)
    (maxImprovementPasses: int)
    (beforeItems: 'T list)
    (afterItems: 'T list)
    : MatchResult<'T>
    =
    Matching.matchItems getId [] score threshold maxImprovementPasses beforeItems afterItems

  let private uniquePairsByKey
    (getId: 'T -> string)
    (getKey: 'T -> string)
    (compatible: 'T -> 'T -> bool)
    (beforeItems: 'T list)
    (afterItems: 'T list)
    : MatchResult<'T>
    =
    let uniqueByKey items =
      items
      |> Seq.groupBy getKey
      |> Seq.choose (fun (key, grouped) ->
        let values = grouped |> Seq.toList
        if values.Length = 1 then Some(key, values.Head) else None)
      |> Map.ofSeq

    let beforeByKey = uniqueByKey beforeItems
    let afterByKey = uniqueByKey afterItems

    let pairs =
      beforeByKey
      |> Map.toList
      |> List.choose (fun (key, beforeItem) ->
        match Map.tryFind key afterByKey with
        | Some afterItem when compatible beforeItem afterItem ->
            Some
              { Before = beforeItem
                After = afterItem
                Score = 1.0
                IsExact = false }
        | _ ->
            None)

    let matchedBeforeIds = pairs |> Seq.map (fun pair -> getId pair.Before) |> Set.ofSeq
    let matchedAfterIds = pairs |> Seq.map (fun pair -> getId pair.After) |> Set.ofSeq

    { Pairs = pairs
      UnmatchedBefore = beforeItems |> List.filter (fun item -> matchedBeforeIds.Contains(getId item) |> not)
      UnmatchedAfter = afterItems |> List.filter (fun item -> matchedAfterIds.Contains(getId item) |> not) }

  let private assemblySimilarity (beforeAssembly: AssemblyModel) (afterAssembly: AssemblyModel) =
    let nameScore = diceSimilarity beforeAssembly.Name afterAssembly.Name
    let fileScore = diceSimilarity beforeAssembly.FileName afterAssembly.FileName
    let pathScore = diceSimilarity beforeAssembly.RelativePath afterAssembly.RelativePath
    let typeScore = jaccardSimilarity beforeAssembly.TypeFingerprints afterAssembly.TypeFingerprints
    let resourceScore =
      jaccardSimilarity
        (beforeAssembly.Resources |> List.map (fun resource -> resource.Name))
        (afterAssembly.Resources |> List.map (fun resource -> resource.Name))

    let total =
      0.32 * nameScore
      + 0.18 * fileScore
      + 0.15 * pathScore
      + 0.28 * typeScore
      + 0.07 * resourceScore

    if total >= 0.35 then Some total else None

  let private siblingTypeStableNameKey (typeDef: TypeModel) =
    $"{typeDef.Kind}|{typeDef.GenericArity}|{typeDef.Name}"

  let private typeContainer (typeDef: TypeModel) =
    match typeDef.DeclaringTypeId with
    | Some declaringTypeId -> Some declaringTypeId
    | None -> Some typeDef.Namespace

  let private memberStableNameKey (memberDef: MemberModel) =
    match memberDef.Kind with
    | "method" ->
        let parameterKey = String.concat "," memberDef.ParameterDescriptors
        $"{memberDef.Kind}|{memberDef.Name}|{memberDef.GenericArity}|{parameterKey}"
    | "property" ->
        let parameterKey = String.concat "," memberDef.ParameterDescriptors
        $"{memberDef.Kind}|{memberDef.Name}|{parameterKey}"
    | _ -> $"{memberDef.Kind}|{memberDef.Name}"

  let private inferNamespaceMovesByKey getKey (beforeTypes: TypeModel list) (afterTypes: TypeModel list) =
    let beforeByKey =
      beforeTypes
      |> Seq.groupBy getKey
      |> Seq.choose (fun (key, grouped) ->
        let values = grouped |> Seq.toList
        if values.Length = 1 then Some(key, values.Head) else None)
      |> Map.ofSeq

    let afterByKey =
      afterTypes
      |> Seq.groupBy getKey
      |> Seq.choose (fun (key, grouped) ->
        let values = grouped |> Seq.toList
        if values.Length = 1 then Some(key, values.Head) else None)
      |> Map.ofSeq

    let evidenceCounts =
      beforeByKey
      |> Map.toSeq
      |> Seq.choose (fun (key, beforeType) ->
        match Map.tryFind key afterByKey with
        | Some afterType when beforeType.Namespace <> afterType.Namespace ->
            Some(struct (beforeType.Namespace, afterType.Namespace))
        | _ ->
            None)
      |> Seq.countBy id
      |> Seq.sortByDescending snd
      |> Seq.toList

    let usedBefore = HashSet<string>(StringComparer.Ordinal)
    let usedAfter = HashSet<string>(StringComparer.Ordinal)
    let accepted = ResizeArray<struct (string * string)>()

    for struct (beforeNamespace, afterNamespace), count in evidenceCounts do
      if count >= 2
         && not (usedBefore.Contains beforeNamespace)
         && not (usedAfter.Contains afterNamespace) then
        usedBefore.Add beforeNamespace |> ignore
        usedAfter.Add afterNamespace |> ignore
        accepted.Add(struct (beforeNamespace, afterNamespace))

    accepted |> Seq.toList |> Set.ofSeq

  let private namespaceCompatible (namespaceMoves: Set<struct (string * string)>) (beforeType: TypeModel) (afterType: TypeModel) =
    beforeType.Namespace = afterType.Namespace
    || namespaceMoves.Contains(struct (beforeType.Namespace, afterType.Namespace))

  let private typeStructuralScore (beforeType: TypeModel) (afterType: TypeModel) =
    let memberScore = jaccardSimilarity beforeType.MemberFingerprints afterType.MemberFingerprints
    let memberCountScore = countSimilarity beforeType.Members.Length afterType.Members.Length
    let baseScore = optionScore beforeType.BaseType afterType.BaseType
    let interfaceScore = jaccardSimilarity beforeType.InterfaceNames afterType.InterfaceNames
    let visibilityScore = exactStringScore beforeType.Visibility afterType.Visibility
    let flagScore =
      (boolScore beforeType.IsAbstract afterType.IsAbstract
       + boolScore beforeType.IsSealed afterType.IsSealed)
      / 2.0

    0.40 * memberScore
    + 0.15 * memberCountScore
    + 0.15 * baseScore
    + 0.10 * interfaceScore
    + 0.10 * visibilityScore
    + 0.10 * flagScore

  let private isInformativeBaseType kind baseType =
    match baseType, kind with
    | Some "System.Object", "class" -> false
    | Some "System.ValueType", "struct" -> false
    | Some "System.Enum", "enum" -> false
    | Some "System.MulticastDelegate", "delegate" -> false
    | Some "System.Delegate", "delegate" -> false
    | Some _, _ -> true
    | None, _ -> false

  let private typeEvidenceUnits (typeDef: TypeModel) =
    let memberEvidence = min 3 typeDef.MemberFingerprints.Length
    let interfaceEvidence = min 2 typeDef.InterfaceNames.Length
    let attributeEvidence = min 2 typeDef.Attributes.Length
    let genericEvidence =
      if typeDef.GenericParameterDescriptors.IsEmpty then
        0
      else
        1

    let baseEvidence =
      if isInformativeBaseType typeDef.Kind typeDef.BaseType then
        1
      else
        0

    let kindEvidence =
      if typeDef.Kind <> "class" then
        1
      else
        0

    let flagEvidence =
      [ typeDef.IsAbstract
        typeDef.IsSealed
        typeDef.IsReadOnly
        typeDef.IsByRefLike ]
      |> List.exists id
      |> fun hasAny -> if hasAny then 1 else 0

    memberEvidence + interfaceEvidence + attributeEvidence + genericEvidence + baseEvidence + kindEvidence + flagEvidence

  let private crossNamespaceEvidenceUnits (beforeType: TypeModel) (afterType: TypeModel) =
    min (typeEvidenceUnits beforeType) (typeEvidenceUnits afterType)

  let private conservativeTypeScore (namespaceMoves: Set<struct (string * string)>) (beforeType: TypeModel) (afterType: TypeModel) =
    if beforeType.Kind <> afterType.Kind || beforeType.GenericArity <> afterType.GenericArity then
      None
    else
      let sameName = beforeType.Name = afterType.Name
      let sameNamespace = beforeType.Namespace = afterType.Namespace
      let movedNamespace = namespaceMoves.Contains(struct (beforeType.Namespace, afterType.Namespace))
      let sameNameCrossNamespace = sameName && not sameNamespace && not movedNamespace
      let nameScore = diceSimilarity beforeType.Name afterType.Name
      let structuralScore = typeStructuralScore beforeType afterType
      let evidenceUnits = crossNamespaceEvidenceUnits beforeType afterType

      let allowed =
        if sameName then
          if sameNamespace || movedNamespace then
            structuralScore >= 0.20
          else
            evidenceUnits >= 2 && structuralScore >= 0.55
        elif sameNamespace then
          nameScore >= 0.88 && structuralScore >= 0.35
        elif movedNamespace then
          nameScore >= 0.94 && structuralScore >= 0.45
        else
          false

      if not allowed then
        None
      else
        let renameCost = if sameName then 0.0 else 1.0 - nameScore
        let moveCost = if sameNamespace then 0.0 else 0.08
        let editCost = 1.0 - structuralScore
        let totalCost = 0.65 * renameCost + 0.20 * moveCost + 0.15 * editCost

        let maxCost =
          if sameName then
            if sameNameCrossNamespace then
              0.12
            else
              0.22
          elif movedNamespace then
            0.16
          else
            0.20

        if totalCost <= maxCost then Some(1.0 - totalCost) else None

  let private directChildMap (types: TypeModel list) =
    types
    |> Seq.groupBy (fun typeDef -> typeDef.DeclaringTypeId)
    |> Seq.map (fun (parentId, grouped) ->
      parentId,
      (grouped
       |> Seq.sortBy (fun typeDef -> typeDef.FullName)
       |> Seq.toList))
    |> Map.ofSeq

  let private directChildren childMap parentId =
    childMap |> Map.tryFind parentId |> Option.defaultValue []

  let private matchSiblingTypes maxImprovementPasses explicitNamespaceMoves (beforeTypes: TypeModel list) (afterTypes: TypeModel list) =
    let exactMatches =
      anchorItems
        (fun (typeDef: TypeModel) -> typeDef.Id)
        [ (fun (typeDef: TypeModel) -> Some typeDef.FullName) ]
        beforeTypes
        afterTypes

    let inferredNamespaceMoves =
      inferNamespaceMovesByKey siblingTypeStableNameKey exactMatches.UnmatchedBefore exactMatches.UnmatchedAfter

    let allowedNamespaceMoves = Set.union explicitNamespaceMoves inferredNamespaceMoves

    let sameNameMatches =
      uniquePairsByKey
        (fun (typeDef: TypeModel) -> typeDef.Id)
        siblingTypeStableNameKey
        (namespaceCompatible allowedNamespaceMoves)
        exactMatches.UnmatchedBefore
        exactMatches.UnmatchedAfter

    let renameMatches =
      candidateItems
        (fun (typeDef: TypeModel) -> typeDef.Id)
        (conservativeTypeScore allowedNamespaceMoves)
        0.75
        maxImprovementPasses
        sameNameMatches.UnmatchedBefore
        sameNameMatches.UnmatchedAfter

    { Pairs = exactMatches.Pairs @ sameNameMatches.Pairs @ renameMatches.Pairs
      UnmatchedBefore = renameMatches.UnmatchedBefore
      UnmatchedAfter = renameMatches.UnmatchedAfter }

  let rec private matchTypeHierarchy
    maxImprovementPasses
    beforeChildrenByParent
    afterChildrenByParent
    explicitNamespaceMoves
    beforeSiblings
    afterSiblings
    =
    let currentLevelMatches = matchSiblingTypes maxImprovementPasses explicitNamespaceMoves beforeSiblings afterSiblings

    let pairedChildren =
      currentLevelMatches.Pairs
      |> List.map (fun pair ->
        let childNamespaceMoves =
          if pair.Before.Namespace = pair.After.Namespace then
            Set.empty
          else
            Set.singleton (struct (pair.Before.Namespace, pair.After.Namespace))

        matchTypeHierarchy
          maxImprovementPasses
          beforeChildrenByParent
          afterChildrenByParent
          childNamespaceMoves
          (directChildren beforeChildrenByParent (Some pair.Before.Id))
          (directChildren afterChildrenByParent (Some pair.After.Id)))

    let removedChildResults =
      currentLevelMatches.UnmatchedBefore
      |> List.map (fun typeDef ->
        matchTypeHierarchy
          maxImprovementPasses
          beforeChildrenByParent
          afterChildrenByParent
          Set.empty
          (directChildren beforeChildrenByParent (Some typeDef.Id))
          [])

    let addedChildResults =
      currentLevelMatches.UnmatchedAfter
      |> List.map (fun typeDef ->
        matchTypeHierarchy
          maxImprovementPasses
          beforeChildrenByParent
          afterChildrenByParent
          Set.empty
          []
          (directChildren afterChildrenByParent (Some typeDef.Id)))

    { Pairs =
        currentLevelMatches.Pairs
        @ (pairedChildren |> List.collect (fun result -> result.Pairs))
      UnmatchedBefore =
        currentLevelMatches.UnmatchedBefore
        @ (pairedChildren |> List.collect (fun result -> result.UnmatchedBefore))
        @ (removedChildResults |> List.collect (fun result -> result.UnmatchedBefore))
      UnmatchedAfter =
        currentLevelMatches.UnmatchedAfter
        @ (pairedChildren |> List.collect (fun result -> result.UnmatchedAfter))
        @ (addedChildResults |> List.collect (fun result -> result.UnmatchedAfter)) }

  let private typeMetadataChanges (beforeType: TypeModel) (afterType: TypeModel) =
    scalarChange "kind" beforeType.Kind afterType.Kind
    @ scalarChange "visibility" beforeType.Visibility afterType.Visibility
    @ optionalScalarChange "base_type" beforeType.BaseType afterType.BaseType
    @ setChange "interfaces" beforeType.InterfaceNames afterType.InterfaceNames
    @ intChange "generic_arity" beforeType.GenericArity afterType.GenericArity
    @ orderedListChange "generic_parameters" beforeType.GenericParameterDescriptors afterType.GenericParameterDescriptors
    @ boolChange "is_abstract" beforeType.IsAbstract afterType.IsAbstract
    @ boolChange "is_sealed" beforeType.IsSealed afterType.IsSealed
    @ boolChange "is_readonly" beforeType.IsReadOnly afterType.IsReadOnly
    @ boolChange "is_byref_like" beforeType.IsByRefLike afterType.IsByRefLike
    @ optionalScalarChange "enum_underlying_type" beforeType.EnumUnderlyingType afterType.EnumUnderlyingType
    @ setChange "attributes" beforeType.Attributes afterType.Attributes

  let private memberStructuralScore (beforeMember: MemberModel) (afterMember: MemberModel) =
    let signatureScore = diceSimilarity beforeMember.SignatureShape afterMember.SignatureShape
    let parameterCountScore = countSimilarity beforeMember.ParameterTypes.Length afterMember.ParameterTypes.Length
    let valueTypeScore = optionScore beforeMember.ValueType afterMember.ValueType
    let visibilityScore = exactStringScore beforeMember.Visibility afterMember.Visibility
    let modifierScore =
      (boolScore beforeMember.IsStatic afterMember.IsStatic
       + boolScore beforeMember.IsAbstract afterMember.IsAbstract
       + boolScore beforeMember.IsVirtual afterMember.IsVirtual)
      / 3.0

    0.45 * signatureScore
    + 0.20 * parameterCountScore
    + 0.15 * valueTypeScore
    + 0.10 * visibilityScore
    + 0.10 * modifierScore

  let private conservativeMemberScore (beforeMember: MemberModel) (afterMember: MemberModel) =
    if beforeMember.Kind <> afterMember.Kind then
      None
    else
      let sameName = beforeMember.Name = afterMember.Name
      let nameScore = diceSimilarity beforeMember.Name afterMember.Name
      let structuralScore = memberStructuralScore beforeMember afterMember
      let parameterDelta = abs (beforeMember.ParameterTypes.Length - afterMember.ParameterTypes.Length)

      let allowed =
        match beforeMember.Kind with
        | "method" ->
            if sameName then
              structuralScore >= 0.25
            else
              parameterDelta <= 1 && nameScore >= 0.93 && structuralScore >= 0.50
        | _ ->
            if sameName then
              structuralScore >= 0.20
            else
              nameScore >= 0.88 && structuralScore >= 0.40

      if not allowed then
        None
      else
        let renameCost = if sameName then 0.0 else 1.0 - nameScore
        let editCost = 1.0 - structuralScore
        let totalCost = 0.70 * renameCost + 0.30 * editCost
        let maxCost = if sameName then 0.25 else 0.18

        if totalCost <= maxCost then Some(1.0 - totalCost) else None

  let private memberMetadataChanges (beforeMember: MemberModel) (afterMember: MemberModel) =
    orderedListChange "parameters" beforeMember.ParameterDescriptors afterMember.ParameterDescriptors
    @ orderedListChange "parameter_names" beforeMember.ParameterNames afterMember.ParameterNames
    @ nestedOrderedListChange "parameter_attributes" beforeMember.ParameterAttributeDescriptors afterMember.ParameterAttributeDescriptors
    @ orderedListChange "generic_parameters" beforeMember.GenericParameterDescriptors afterMember.GenericParameterDescriptors
    @ optionalScalarChange "return_contract" beforeMember.ReturnDescriptor afterMember.ReturnDescriptor
    @ scalarChange "visibility" beforeMember.Visibility afterMember.Visibility
    @ boolChange "is_static" beforeMember.IsStatic afterMember.IsStatic
    @ boolChange "is_abstract" beforeMember.IsAbstract afterMember.IsAbstract
    @ boolChange "is_virtual" beforeMember.IsVirtual afterMember.IsVirtual
    @ boolChange "is_const" beforeMember.IsConst afterMember.IsConst
    @ boolChange "is_readonly" beforeMember.IsReadOnly afterMember.IsReadOnly
    @ optionalScalarChange "constant_value" beforeMember.ConstantValue afterMember.ConstantValue
    @ boolChange "is_extension_method" beforeMember.IsExtensionMethod afterMember.IsExtensionMethod
    @ optionalScalarChange "getter_visibility" beforeMember.GetterVisibility afterMember.GetterVisibility
    @ optionalScalarChange "setter_visibility" beforeMember.SetterVisibility afterMember.SetterVisibility
    @ optionalScalarChange "adder_visibility" beforeMember.AdderVisibility afterMember.AdderVisibility
    @ optionalScalarChange "remover_visibility" beforeMember.RemoverVisibility afterMember.RemoverVisibility
    @ optionalScalarChange "invoker_visibility" beforeMember.InvokerVisibility afterMember.InvokerVisibility
    @ optionalScalarChange "getter_contract" beforeMember.GetterContract afterMember.GetterContract
    @ optionalScalarChange "setter_contract" beforeMember.SetterContract afterMember.SetterContract
    @ optionalScalarChange "adder_contract" beforeMember.AdderContract afterMember.AdderContract
    @ optionalScalarChange "remover_contract" beforeMember.RemoverContract afterMember.RemoverContract
    @ optionalScalarChange "invoker_contract" beforeMember.InvokerContract afterMember.InvokerContract
    @ optionalScalarChange "value_type" beforeMember.ValueType afterMember.ValueType
    @ setChange "attributes" beforeMember.Attributes afterMember.Attributes

  let private resourceMetadataChanges (beforeResource: ResourceModel) (afterResource: ResourceModel) =
    scalarChange "kind" beforeResource.ResourceKind afterResource.ResourceKind
    @ optionalScalarChange "size" (beforeResource.Size |> Option.map string) (afterResource.Size |> Option.map string)
    @ optionalScalarChange "sha256" beforeResource.Sha256 afterResource.Sha256

  let private assemblyMetadataChanges (beforeAssembly: AssemblyModel) (afterAssembly: AssemblyModel) =
    optionalScalarChange "version" beforeAssembly.Version afterAssembly.Version
    @ setChange "attributes" beforeAssembly.Attributes afterAssembly.Attributes

  let private diffResources maxImprovementPasses (beforeAssembly: AssemblyModel) (afterAssembly: AssemblyModel) =
    let exactPairs =
      anchorItems
        (fun (resource: ResourceModel) -> resource.Id)
        [ (fun (resource: ResourceModel) -> Some resource.Name) ]
        beforeAssembly.Resources
        afterAssembly.Resources

    let renameableBefore, directRemoveBefore =
      exactPairs.UnmatchedBefore
      |> List.partition (fun resource -> resource.Sha256.IsSome)

    let renameableAfter, directAddAfter =
      exactPairs.UnmatchedAfter
      |> List.partition (fun resource -> resource.Sha256.IsSome)

    let renamePairs =
      candidateItems
        (fun (resource: ResourceModel) -> resource.Id)
        (fun (beforeResource: ResourceModel) (afterResource: ResourceModel) ->
          if beforeResource.ResourceKind = afterResource.ResourceKind && beforeResource.Sha256 = afterResource.Sha256 then
            Some 1.0
          else
            None)
        1.0
        maxImprovementPasses
        renameableBefore
        renameableAfter

    let allPairs = exactPairs.Pairs @ renamePairs.Pairs

    let pairOperations =
      allPairs
      |> List.collect (fun pair ->
        [ if pair.Before.Name <> pair.After.Name then
            makeOperation
              "resource"
              "rename"
              "resource"
              (Some pair.Before.Id)
              (Some pair.After.Id)
              (Some pair.Before.Name)
              (Some pair.After.Name)
              (Some beforeAssembly.Name)
              (Some afterAssembly.Name)
              (Some pair.Score)
              []

          let metadataChanges = resourceMetadataChanges pair.Before pair.After

          if not metadataChanges.IsEmpty then
            makeOperation
              "resource"
              "modify"
              "resource"
              (Some pair.Before.Id)
              (Some pair.After.Id)
              (Some pair.Before.Name)
              (Some pair.After.Name)
              (Some beforeAssembly.Name)
              (Some afterAssembly.Name)
              (Some pair.Score)
              metadataChanges ])

    let removeOperations =
      (directRemoveBefore @ renamePairs.UnmatchedBefore)
      |> List.map (fun resource ->
        makeOperation
          "resource"
          "remove"
          "resource"
          (Some resource.Id)
          None
          (Some resource.Name)
          None
          (Some beforeAssembly.Name)
          None
          None
          [])

    let addOperations =
      (directAddAfter @ renamePairs.UnmatchedAfter)
      |> List.map (fun resource ->
        makeOperation
          "resource"
          "add"
          "resource"
          None
          (Some resource.Id)
          None
          (Some resource.Name)
          None
          (Some afterAssembly.Name)
          None
          [])

    pairOperations @ removeOperations @ addOperations |> sortOperations

  let private diffTypeMembers maxImprovementPasses (typePair: PairMatch<TypeModel>) =
    let exactMemberMatches =
      anchorItems
        (fun (memberDef: MemberModel) -> memberDef.Id)
        [ (fun (memberDef: MemberModel) -> Some memberDef.ExactKey) ]
        typePair.Before.Members
        typePair.After.Members

    let stableNameMatches =
      uniquePairsByKey
        (fun (memberDef: MemberModel) -> memberDef.Id)
        memberStableNameKey
        (fun (_: MemberModel) (_: MemberModel) -> true)
        exactMemberMatches.UnmatchedBefore
        exactMemberMatches.UnmatchedAfter

    let renameMatches =
      candidateItems
        (fun (memberDef: MemberModel) -> memberDef.Id)
        conservativeMemberScore
        0.75
        maxImprovementPasses
        stableNameMatches.UnmatchedBefore
        stableNameMatches.UnmatchedAfter

    let matchedMembers = exactMemberMatches.Pairs @ stableNameMatches.Pairs @ renameMatches.Pairs

    let typeOperations =
      [ if typePair.Before.Name <> typePair.After.Name then
          makeOperation
            "type"
            "rename"
            typePair.Before.Kind
            (Some typePair.Before.Id)
            (Some typePair.After.Id)
            (Some typePair.Before.FullName)
            (Some typePair.After.FullName)
            (typeContainer typePair.Before)
            (typeContainer typePair.After)
            (Some typePair.Score)
            []

        if typePair.Before.Namespace <> typePair.After.Namespace
           || typePair.Before.DeclaringTypeId <> typePair.After.DeclaringTypeId then
          makeOperation
            "type"
            "move"
            typePair.Before.Kind
            (Some typePair.Before.Id)
            (Some typePair.After.Id)
            (Some typePair.Before.FullName)
            (Some typePair.After.FullName)
            (typeContainer typePair.Before)
            (typeContainer typePair.After)
            (Some typePair.Score)
            []

        let metadataChanges = typeMetadataChanges typePair.Before typePair.After

        if not metadataChanges.IsEmpty then
          makeOperation
            "type"
            "modify"
            typePair.Before.Kind
            (Some typePair.Before.Id)
            (Some typePair.After.Id)
            (Some typePair.Before.FullName)
            (Some typePair.After.FullName)
            (typeContainer typePair.Before)
            (typeContainer typePair.After)
            (Some typePair.Score)
            metadataChanges ]

    let matchedMemberOperations =
      matchedMembers
      |> List.collect (fun pair ->
        [ if pair.Before.Name <> pair.After.Name then
            makeOperation
              "member"
              "rename"
              pair.Before.Kind
              (Some pair.Before.Id)
              (Some pair.After.Id)
              (Some pair.Before.DisplayName)
              (Some pair.After.DisplayName)
              (Some pair.Before.DeclaringTypeName)
              (Some pair.After.DeclaringTypeName)
              (Some pair.Score)
              []

          let metadataChanges = memberMetadataChanges pair.Before pair.After

          if not metadataChanges.IsEmpty then
            makeOperation
              "member"
              "modify"
              pair.Before.Kind
              (Some pair.Before.Id)
              (Some pair.After.Id)
              (Some pair.Before.DisplayName)
              (Some pair.After.DisplayName)
              (Some pair.Before.DeclaringTypeName)
              (Some pair.After.DeclaringTypeName)
              (Some pair.Score)
              metadataChanges ])

    let removeOperations =
      renameMatches.UnmatchedBefore
      |> List.map (fun memberDef ->
        makeOperation
          "member"
          "remove"
          memberDef.Kind
          (Some memberDef.Id)
          None
          (Some memberDef.DisplayName)
          None
          (Some typePair.Before.FullName)
          None
          None
          [])

    let addOperations =
      renameMatches.UnmatchedAfter
      |> List.map (fun memberDef ->
        makeOperation
          "member"
          "add"
          memberDef.Kind
          None
          (Some memberDef.Id)
          None
          (Some memberDef.DisplayName)
          None
          (Some typePair.After.FullName)
          None
          [])

    { TypeOperations = typeOperations |> sortOperations
      MemberOperations = matchedMemberOperations @ removeOperations @ addOperations |> sortOperations }

  let private diffAssemblyPair maxImprovementPasses (pair: PairMatch<AssemblyModel>) =
    let resourceOperations = diffResources maxImprovementPasses pair.Before pair.After
    let beforeChildrenByParent = directChildMap pair.Before.Types
    let afterChildrenByParent = directChildMap pair.After.Types

    let typeHierarchy =
      matchTypeHierarchy
        maxImprovementPasses
        beforeChildrenByParent
        afterChildrenByParent
        Set.empty
        (directChildren beforeChildrenByParent None)
        (directChildren afterChildrenByParent None)

    let matchedTypePairs = typeHierarchy.Pairs
    let typeDiffs = matchedTypePairs |> List.map (diffTypeMembers maxImprovementPasses)

    let typeOperations =
      let matchedOps = typeDiffs |> List.collect (fun typeDiff -> typeDiff.TypeOperations)

      let removeOps =
        typeHierarchy.UnmatchedBefore
        |> List.map (fun typeDef ->
          makeOperation
            "type"
            "remove"
            typeDef.Kind
            (Some typeDef.Id)
            None
            (Some typeDef.FullName)
            None
            (typeContainer typeDef)
            None
            None
            [])

      let addOps =
        typeHierarchy.UnmatchedAfter
        |> List.map (fun typeDef ->
          makeOperation
            "type"
            "add"
            typeDef.Kind
            None
            (Some typeDef.Id)
            None
            (Some typeDef.FullName)
            None
            (typeContainer typeDef)
            None
            [])

      matchedOps @ removeOps @ addOps |> sortOperations

    let memberOperations =
      typeDiffs
      |> List.collect (fun typeDiff -> typeDiff.MemberOperations)
      |> sortOperations

    let assemblyChanges = assemblyMetadataChanges pair.Before pair.After

    let assemblyOperations =
      [ if pair.Before.Name <> pair.After.Name then
          makeOperation
            "assembly"
            "rename"
            "assembly"
            (Some pair.Before.Id)
            (Some pair.After.Id)
            (Some pair.Before.Name)
            (Some pair.After.Name)
            (Some pair.Before.RelativePath)
            (Some pair.After.RelativePath)
            (Some pair.Score)
            []

        if pair.Before.RelativePath <> pair.After.RelativePath then
          makeOperation
            "assembly"
            "move"
            "assembly"
            (Some pair.Before.Id)
            (Some pair.After.Id)
            (Some pair.Before.RelativePath)
            (Some pair.After.RelativePath)
            None
            None
            (Some pair.Score)
            []

        if not assemblyChanges.IsEmpty then
          makeOperation
            "assembly"
            "modify"
            "assembly"
            (Some pair.Before.Id)
            (Some pair.After.Id)
            (Some pair.Before.Name)
            (Some pair.After.Name)
            (Some pair.Before.RelativePath)
            (Some pair.After.RelativePath)
            (Some pair.Score)
            assemblyChanges ]

    { BeforeAssembly = Some pair.Before
      AfterAssembly = Some pair.After
      MatchScore = Some pair.Score
      Operations = assemblyOperations |> sortOperations
      ResourceOperations = resourceOperations
      TypeOperations = typeOperations
      MemberOperations = memberOperations }

  let compareAssembliesWithOptions maxImprovementPasses (beforeAssemblies: AssemblyModel list) (afterAssemblies: AssemblyModel list) =
    let beforeAssemblies = beforeAssemblies |> List.sortWith compareAssemblyModels
    let afterAssemblies = afterAssemblies |> List.sortWith compareAssemblyModels

    let assemblyMatches =
      Matching.matchItems
        (fun (assemblyDef: AssemblyModel) -> assemblyDef.Id)
        [ (fun (assemblyDef: AssemblyModel) -> Some assemblyDef.RelativePath)
          (fun (assemblyDef: AssemblyModel) -> Some assemblyDef.Name) ]
        assemblySimilarity
        0.35
        maxImprovementPasses
        beforeAssemblies
        afterAssemblies

    let matchedDiffs = assemblyMatches.Pairs |> List.map (diffAssemblyPair maxImprovementPasses)

    let removeDiffs =
      assemblyMatches.UnmatchedBefore
      |> List.map (fun assemblyDef ->
        { BeforeAssembly = Some assemblyDef
          AfterAssembly = None
          MatchScore = None
          Operations =
            [ makeOperation
                "assembly"
                "remove"
                "assembly"
                (Some assemblyDef.Id)
                None
                (Some assemblyDef.Name)
                None
                (Some assemblyDef.RelativePath)
                None
                None
                [] ]
          ResourceOperations = []
          TypeOperations = []
          MemberOperations = [] })

    let addDiffs =
      assemblyMatches.UnmatchedAfter
      |> List.map (fun assemblyDef ->
        { BeforeAssembly = None
          AfterAssembly = Some assemblyDef
          MatchScore = None
          Operations =
            [ makeOperation
                "assembly"
                "add"
                "assembly"
                None
                (Some assemblyDef.Id)
                None
                (Some assemblyDef.Name)
                None
                (Some assemblyDef.RelativePath)
                None
                [] ]
          ResourceOperations = []
          TypeOperations = []
          MemberOperations = [] })

    matchedDiffs @ removeDiffs @ addDiffs |> List.sortWith compareAssemblyDiffs

  let compareAssemblies (beforeAssemblies: AssemblyModel list) (afterAssemblies: AssemblyModel list) =
    compareAssembliesWithOptions 4 beforeAssemblies afterAssemblies
