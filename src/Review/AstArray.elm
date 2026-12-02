module Review.AstArray exposing
    ( AstArray, build
    , visit
    , AstNode(..)
    )

{-|

@docs AstArray, build
@docs NodeKind, visit

-}

-- TODO Use AstArray to get parent element?

import Array exposing (Array)
import Elm.Syntax.Declaration as Declaration exposing (Declaration)
import Elm.Syntax.Expression as Expression exposing (Expression)
import Elm.Syntax.Infix as Infix
import Elm.Syntax.Node exposing (Node(..))
import Elm.Syntax.Pattern exposing (Pattern)
import Review.Resources.ScopeId as ScopeId
import Review.Resources.ScopeInternal exposing (ScopeId)
import Review.Resources.ScopeOrigin as ScopeOrigin exposing (ScopeOrigin)


type AstArray
    = AstArray (Array ArrayElement)


type alias ArrayElement =
    { astNode : AstNode
    , hasSiblings : Bool
    , hasChildren : Bool
    }


type AstNode
    = Decl () (Node Declaration)
    | Scope ScopeId ScopeOrigin
    | Expression () (Node Expression)
    | CaseBranch (Node Expression.CaseBlock) ( Node Pattern, Node Expression )
    | LetDecl (Node Expression.LetBlock) (Node Expression.LetDeclaration)


build : List (Node Declaration) -> AstArray
build declarations =
    foldlWithSibling
        (\((Node nodeRange decl) as node) hasSiblings ( scopeIdCounter, acc ) ->
            let
                array : Array ArrayElement
                array =
                    Array.push { astNode = Decl () node, hasChildren = True, hasSiblings = hasSiblings } acc
            in
            case decl of
                Declaration.FunctionDeclaration function ->
                    let
                        (Node _ { expression, arguments }) =
                            function.declaration
                    in
                    case arguments of
                        [] ->
                            fromExpr False expression ( scopeIdCounter, array )

                        _ :: _ ->
                            let
                                ( scopeId, newScopeIdCounter ) =
                                    ScopeId.new scopeIdCounter
                            in
                            fromExpr
                                False
                                expression
                                ( newScopeIdCounter
                                , Array.push
                                    { astNode = Scope scopeId (ScopeOrigin.Function (Node nodeRange function) ScopeOrigin.TopLevelFunction)
                                    , hasChildren = True
                                    , hasSiblings = False
                                    }
                                    array
                                )

                _ ->
                    ( scopeIdCounter, array )
        )
        ( ScopeId.counter, Array.empty )
        declarations
        |> Tuple.second
        |> AstArray


fromExpr : Bool -> Node Expression -> ( ScopeId.Counter, Array ArrayElement ) -> ( ScopeId.Counter, Array ArrayElement )
fromExpr nodeHasSiblings ((Node range nodeExpr) as node) ( scopeIdCounter, initialArray ) =
    let
        initialNode : AstNode
        initialNode =
            Expression () node

        pushCurrentNode : Bool -> Array ArrayElement
        pushCurrentNode hasChildren =
            Array.push { astNode = initialNode, hasChildren = hasChildren, hasSiblings = nodeHasSiblings } initialArray

        addCurrentNode : Bool -> ( ScopeId.Counter, Array ArrayElement )
        addCurrentNode hasChildren =
            ( scopeIdCounter, pushCurrentNode hasChildren )

        addCurrentNodeInNewScope : ScopeOrigin -> ( ScopeId.Counter, Array ArrayElement )
        addCurrentNodeInNewScope scopeOrigin =
            let
                ( scopeId, newScopeIdCounter ) =
                    ScopeId.new scopeIdCounter
            in
            ( newScopeIdCounter
            , initialArray
                |> Array.push { astNode = Scope scopeId scopeOrigin, hasChildren = True, hasSiblings = nodeHasSiblings }
                |> Array.push { astNode = initialNode, hasChildren = True, hasSiblings = False }
            )
    in
    case nodeExpr of
        Expression.Application expressions ->
            foldlWithSibling
                (\e hasSiblings v -> fromExpr hasSiblings e v)
                (addCurrentNode True)
                expressions

        Expression.ListExpr [] ->
            addCurrentNode False

        Expression.ListExpr elements ->
            foldlWithSibling (\e hasSiblings v -> fromExpr hasSiblings e v)
                (addCurrentNode True)
                elements

        Expression.OperatorApplication _ direction left right ->
            case direction of
                Infix.Right ->
                    fromExpr
                        False
                        left
                        (fromExpr
                            True
                            right
                            (addCurrentNode True)
                        )

                _ ->
                    fromExpr
                        False
                        right
                        (fromExpr
                            True
                            left
                            (addCurrentNode True)
                        )

        Expression.IfBlock cond then_ else_ ->
            fromExpr
                False
                else_
                (fromExpr
                    True
                    then_
                    (fromExpr
                        True
                        cond
                        (addCurrentNode True)
                    )
                )

        Expression.ParenthesizedExpression expr ->
            fromExpr False expr (addCurrentNode True)

        Expression.LetExpression letBlock ->
            let
                letBlockNode : Node Expression.LetBlock
                letBlockNode =
                    Node range letBlock
            in
            fromExpr
                False
                letBlock.expression
                (List.foldl
                    (\((Node letRange let_) as letNode) ( counter, acc ) ->
                        let
                            accWithLetDecl : Array ArrayElement
                            accWithLetDecl =
                                Array.push { astNode = LetDecl letBlockNode letNode, hasChildren = True, hasSiblings = True } acc
                        in
                        case let_ of
                            Expression.LetFunction function ->
                                let
                                    (Node _ decl) =
                                        function.declaration
                                in
                                case decl.arguments of
                                    [] ->
                                        fromExpr False
                                            decl.expression
                                            ( counter
                                            , accWithLetDecl
                                            )

                                    _ :: _ ->
                                        let
                                            ( scopeId, newScopeIdCounter ) =
                                                ScopeId.new counter
                                        in
                                        fromExpr
                                            False
                                            decl.expression
                                            ( newScopeIdCounter
                                            , Array.push
                                                { astNode = Scope scopeId (ScopeOrigin.Function (Node letRange function) ScopeOrigin.LetFunction)
                                                , hasChildren = True
                                                , hasSiblings = False
                                                }
                                                accWithLetDecl
                                            )

                            Expression.LetDestructuring _ expr ->
                                fromExpr False
                                    expr
                                    ( counter
                                    , accWithLetDecl
                                    )
                    )
                    (addCurrentNodeInNewScope (ScopeOrigin.LetBlock (Node range letBlock)))
                    letBlock.declarations
                )

        Expression.CaseExpression caseBlock ->
            let
                caseBlockNode : Node Expression.CaseBlock
                caseBlockNode =
                    Node range caseBlock
            in
            foldlWithSibling
                (\(( _, expr ) as caseBranch) hasSiblings ( counter, acc ) ->
                    let
                        ( scopeId, newScopeIdCounter ) =
                            ScopeId.new counter
                    in
                    fromExpr
                        False
                        expr
                        ( newScopeIdCounter
                        , acc
                            |> Array.push { astNode = CaseBranch caseBlockNode caseBranch, hasChildren = True, hasSiblings = hasSiblings }
                            |> Array.push { astNode = Scope scopeId (ScopeOrigin.CaseBranch caseBranch), hasChildren = True, hasSiblings = False }
                        )
                )
                (fromExpr True caseBlock.expression (addCurrentNode True))
                caseBlock.cases

        Expression.LambdaExpression lambda ->
            let
                ( scopeId, newScopeIdCounter ) =
                    ScopeId.new scopeIdCounter
            in
            fromExpr
                False
                lambda.expression
                ( newScopeIdCounter
                , pushCurrentNode True
                    |> Array.push { astNode = Scope scopeId (ScopeOrigin.Lambda (Node range lambda)), hasChildren = True, hasSiblings = False }
                )

        Expression.TupledExpression expressions ->
            foldlWithSibling (\e hasSiblings v -> fromExpr hasSiblings e v) (addCurrentNode True) expressions

        Expression.RecordExpr fields ->
            foldlWithSibling (\(Node _ ( _, expr )) hasSiblings v -> fromExpr hasSiblings expr v) (addCurrentNode True) fields

        Expression.RecordUpdateExpression _ setters ->
            foldlWithSibling (\(Node _ ( _, expr )) hasSiblings v -> fromExpr hasSiblings expr v) (addCurrentNode True) setters

        Expression.Negation expr ->
            fromExpr False expr (addCurrentNode True)

        Expression.RecordAccess expr _ ->
            fromExpr False expr (addCurrentNode True)

        _ ->
            addCurrentNode False


foldlWithSibling : (a -> Bool -> b -> b) -> b -> List a -> b
foldlWithSibling fn acc list =
    case list of
        [] ->
            acc

        element :: siblings ->
            let
                hasSiblings : Bool
                hasSiblings =
                    case siblings of
                        [] ->
                            False

                        _ :: _ ->
                            True
            in
            foldlWithSibling fn (fn element hasSiblings acc) siblings


visit :
    AstArray
    -> (AstNode -> a -> a)
    -> (AstNode -> a -> a)
    -> a
    -> a
visit (AstArray astArray) onEnter onExit initial =
    Array.foldl (\cellData a -> visitAstNode onEnter onExit cellData a) ( [], initial ) astArray
        |> Tuple.second


visitAstNode :
    (AstNode -> a -> a)
    -> (AstNode -> a -> a)
    -> ArrayElement
    -> ( List (List AstNode), a )
    -> ( List (List AstNode), a )
visitAstNode onEnter onExit { astNode, hasChildren, hasSiblings } ( parentStack, acc ) =
    let
        newErrorsAndContext : a
        newErrorsAndContext =
            onEnter astNode acc
    in
    if hasChildren then
        let
            newParentStack : List (List AstNode)
            newParentStack =
                if hasSiblings then
                    [ astNode ] :: parentStack

                else
                    case parentStack of
                        [] ->
                            [ [ astNode ] ]

                        previousParents :: otherParents ->
                            (astNode :: previousParents) :: otherParents
        in
        ( newParentStack, newErrorsAndContext )

    else if hasSiblings then
        ( parentStack, onExit astNode newErrorsAndContext )

    else
        -- No siblings, exit visit all the parents
        case parentStack of
            [] ->
                ( parentStack, onExit astNode newErrorsAndContext )

            parents :: otherParents ->
                ( otherParents, List.foldl onExit newErrorsAndContext (astNode :: parents) )
