namespace DotNetDiff

open System
open System.Collections.Generic
open System.Text

module Matching =
  type Candidate<'T> =
    { Before: 'T
      After: 'T
      Score: float }

  let normalizeName (value: string) =
    if String.IsNullOrWhiteSpace value then
      String.Empty
    else
      let builder = StringBuilder(value.Length)

      for character in value.ToLowerInvariant() do
        if Char.IsLetterOrDigit character then
          builder.Append(character) |> ignore

      builder.ToString()

  let private bigrams (value: string) =
    let normalized = normalizeName value

    if normalized.Length <= 1 then
      [ normalized ]
    else
      [ for index in 0 .. normalized.Length - 2 -> normalized.Substring(index, 2) ]

  let diceSimilarity (left: string) (right: string) =
    if String.Equals(left, right, StringComparison.Ordinal) then
      1.0
    else
      let leftBigrams = bigrams left
      let rightBigrams = bigrams right

      if leftBigrams = [ String.Empty ] || rightBigrams = [ String.Empty ] then
        0.0
      else
        let counts = Dictionary<string, int>(StringComparer.Ordinal)

        for bigram in leftBigrams do
          let current =
            match counts.TryGetValue bigram with
            | true, value -> value
            | _ -> 0

          counts.[bigram] <- current + 1

        let mutable overlap = 0

        for bigram in rightBigrams do
          match counts.TryGetValue bigram with
          | true, value when value > 0 ->
              counts.[bigram] <- value - 1
              overlap <- overlap + 1
          | _ -> ()

        (2.0 * float overlap) / float (leftBigrams.Length + rightBigrams.Length)

  let jaccardSimilarity (left: seq<string>) (right: seq<string>) =
    let leftSet = HashSet<string>(left, StringComparer.Ordinal)
    let rightSet = HashSet<string>(right, StringComparer.Ordinal)

    if leftSet.Count = 0 && rightSet.Count = 0 then
      1.0
    elif leftSet.Count = 0 || rightSet.Count = 0 then
      0.0
    else
      let intersection = HashSet<string>(leftSet, StringComparer.Ordinal)
      intersection.IntersectWith rightSet

      let union = HashSet<string>(leftSet, StringComparer.Ordinal)
      union.UnionWith rightSet

      float intersection.Count / float union.Count

  let sameSet left right =
    let normalize items = items |> Seq.distinct |> Seq.sort |> Seq.toList
    normalize left = normalize right

  let private tryUniqueKey key items =
    items
    |> List.choose (fun item ->
      match key item with
      | Some value when not (String.IsNullOrWhiteSpace value) -> Some(value, item)
      | _ -> None)
    |> Seq.groupBy fst
    |> Seq.choose (fun (groupKey, groupItems) ->
      let values = groupItems |> Seq.map snd |> Seq.toList

      if values.Length = 1 then
        Some(groupKey, values.Head)
      else
        None)
    |> dict

  let matchItems getId exactKeys score threshold maxImprovementPasses beforeItems afterItems =
    let fixedPairs = ResizeArray<PairMatch<'T>>()

    let mutable remainingBefore = beforeItems
    let mutable remainingAfter = afterItems

    for exactKey in exactKeys do
      let beforeByKey = tryUniqueKey exactKey remainingBefore
      let afterByKey = tryUniqueKey exactKey remainingAfter

      let matchedKeys =
        beforeByKey.Keys
        |> Seq.filter (fun key -> afterByKey.ContainsKey key)
        |> Seq.toList

      if not matchedKeys.IsEmpty then
        let matchedBeforeIds =
          matchedKeys
          |> Seq.map (fun key ->
            let beforeItem = beforeByKey.[key]
            let afterItem = afterByKey.[key]

            fixedPairs.Add
              { Before = beforeItem
                After = afterItem
                Score = 1.0
                IsExact = true }

            getId beforeItem)
          |> Set.ofSeq

        let matchedAfterIds =
          matchedKeys
          |> Seq.map (fun key -> getId afterByKey.[key])
          |> Set.ofSeq

        remainingBefore <- remainingBefore |> List.filter (fun item -> matchedBeforeIds.Contains(getId item) |> not)
        remainingAfter <- remainingAfter |> List.filter (fun item -> matchedAfterIds.Contains(getId item) |> not)

    let candidates =
      [ for beforeItem in remainingBefore do
          for afterItem in remainingAfter do
            match score beforeItem afterItem with
            | Some candidateScore when candidateScore >= threshold ->
                yield
                  { Before = beforeItem
                    After = afterItem
                    Score = candidateScore }
            | _ -> () ]
      |> List.sortByDescending (fun candidate -> candidate.Score)

    let matchedBefore = HashSet<string>(StringComparer.Ordinal)
    let matchedAfter = HashSet<string>(StringComparer.Ordinal)
    let scoredPairs = ResizeArray<PairMatch<'T>>()

    for candidate in candidates do
      let beforeId = getId candidate.Before
      let afterId = getId candidate.After

      if not (matchedBefore.Contains beforeId) && not (matchedAfter.Contains afterId) then
        matchedBefore.Add beforeId |> ignore
        matchedAfter.Add afterId |> ignore
        scoredPairs.Add
          { Before = candidate.Before
            After = candidate.After
            Score = candidate.Score
            IsExact = false }

    let scoreLookup = Dictionary<struct (string * string), float>()

    for candidate in candidates do
      let key = struct (getId candidate.Before, getId candidate.After)
      scoreLookup.[key] <- candidate.Score

    let tryScore beforeId afterId =
      match scoreLookup.TryGetValue(struct (beforeId, afterId)) with
      | true, candidateScore -> Some candidateScore
      | _ -> None

    let pairArray = scoredPairs.ToArray()
    let mutable pass = 0
    let mutable improved = true

    while improved && pass < maxImprovementPasses do
      improved <- false
      pass <- pass + 1

      for leftIndex in 0 .. pairArray.Length - 2 do
        for rightIndex in leftIndex + 1 .. pairArray.Length - 1 do
          let leftPair = pairArray.[leftIndex]
          let rightPair = pairArray.[rightIndex]
          let leftBeforeId = getId leftPair.Before
          let rightBeforeId = getId rightPair.Before
          let leftAfterId = getId leftPair.After
          let rightAfterId = getId rightPair.After

          match tryScore leftBeforeId rightAfterId, tryScore rightBeforeId leftAfterId with
          | Some leftSwapScore, Some rightSwapScore when leftSwapScore + rightSwapScore > leftPair.Score + rightPair.Score + 0.05 ->
              pairArray.[leftIndex] <-
                { Before = leftPair.Before
                  After = rightPair.After
                  Score = leftSwapScore
                  IsExact = false }

              pairArray.[rightIndex] <-
                { Before = rightPair.Before
                  After = leftPair.After
                  Score = rightSwapScore
                  IsExact = false }

              improved <- true
          | _ -> ()

    let fixedBeforeIds = fixedPairs |> Seq.map (fun pair -> getId pair.Before) |> Set.ofSeq
    let fixedAfterIds = fixedPairs |> Seq.map (fun pair -> getId pair.After) |> Set.ofSeq
    let greedyBeforeIds = pairArray |> Seq.map (fun pair -> getId pair.Before) |> Set.ofSeq
    let greedyAfterIds = pairArray |> Seq.map (fun pair -> getId pair.After) |> Set.ofSeq

    { Pairs = (fixedPairs |> Seq.toList) @ (pairArray |> Array.toList)
      UnmatchedBefore =
        remainingBefore
        |> List.filter (fun item ->
          let itemId = getId item
          fixedBeforeIds.Contains itemId |> not && greedyBeforeIds.Contains itemId |> not)
      UnmatchedAfter =
        remainingAfter
        |> List.filter (fun item ->
          let itemId = getId item
          fixedAfterIds.Contains itemId |> not && greedyAfterIds.Contains itemId |> not) }
