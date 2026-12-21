import Data.List
import Data.Maybe

type Index = Int

data BExp = Prim Bool | IdRef Index | Not BExp | And BExp BExp | Or BExp BExp
            deriving (Eq, Ord, Show)

type Env = [(Index, Bool)]

type NodeId = Int

type BDDNode =  (NodeId, (Index, NodeId, NodeId))

type BDD = (NodeId, [BDDNode])

------------------------------------------------------
-- PART I

-- Pre: The item is in the given table
lookUp :: Eq a => a -> [(a, b)] -> b
lookUp key = fromJust . lookup key

checkSat :: BDD -> Env -> Bool
checkSat (1, _) _ = True
checkSat (0, _) _ = False
checkSat (id, nodes) env =
    if boolVal
        then checkSat (right, nodes) env
        else checkSat (left, nodes) env
    where
        (rootIndex, left, right) = lookUp id nodes
        boolVal = lookUp rootIndex env
{-
sat :: BDD -> [[(Index, Bool)]]
sat = go []
    where
        go :: Env -> BDD -> [Env]
        go env (1, _) = [env]
        go _ (0, _) = []
        go env (id, nodes) = go leftEnv (left, nodes) ++ go rightEnv (right, nodes) 
            where
                (rootIndex, left, right) = lookUp id nodes
                leftEnv = (rootIndex, False) : env
                rightEnv = (rootIndex, True) : env
-}

sat :: BDD -> [Env]
sat (0, _) = []
sat (1, _) = [[]]
sat (id, nodes) =
    [(index, False) : env | env <- sat (left, nodes)] ++
    [(index, True) : env | env <- sat (right, nodes)]
    where
        (index, left, right) = lookUp id nodes

------------------------------------------------------
-- PART II
{-
simplify :: BExp -> BExp
simplify (Not (Prim True)) = Prim False
simplify (Not (Prim _)) = Prim True
simplify (And (Prim True) (Prim True)) = Prim True
simplify (And (Prim _) (Prim _)) = Prim False
simplify (Or (Prim False) (Prim False)) = Prim False
simplify (Or (Prim _) (Prim _)) = Prim True
simplify exp = exp
-}

simplify :: BExp -> BExp
simplify (Not (Prim b)) = Prim (not b)
simplify (And (Prim b1) (Prim b2)) = Prim (b1 && b2)
simplify (Or (Prim b1) (Prim b2)) = Prim (b1 || b2)
simplify exp = exp

restrict :: BExp -> Index -> Bool -> BExp
restrict exp index boolVal =
    case exp of
        IdRef index'
            | index == index' -> Prim boolVal
            | otherwise -> IdRef index'
        Not exp' -> simplify (Not (restrict exp' index boolVal))
        And exp1 exp2 -> simplify (And (restrict exp1 index boolVal ) (restrict exp2 index boolVal ))
        Or exp1 exp2 -> simplify (Or (restrict exp1 index boolVal ) (restrict exp2 index boolVal ))
        exp' -> exp'

------------------------------------------------------
-- PART III

-- Pre: Each variable index in the BExp appears exactly once
--     in the Index list; there are no other elements
-- The question suggests the following definition (in terms of buildBDD')
-- but you are free to implement the function differently if you wish.
{-
buildBDD :: BExp -> [Index] -> BDD
buildBDD exp indexes = buildy exp 2 indexes
    where
        buildy :: BExp -> NodeId -> [Index] -> BDD
        buildy exp id (i:[]) = (id, [(id, (i, leftId, rightId))])
            where
                Prim leftBool = simplify $ restrict exp i False
                Prim rightBool = simplify $ restrict exp i True
                leftId = fromEnum leftBool
                rightId = fromEnum rightBool

        buildy exp id (i:is) = (id, (id, (i, leftId, rightId)) : leftNodes ++ rightNodes)
            where
                leftId = 2 * id
                rightId = leftId + 1
                leftExp = simplify $ restrict exp i False
                rightExp = simplify $ restrict exp i True
                (_, leftNodes) = buildy leftExp leftId is
                (_, rightNodes) = buildy rightExp rightId is
                -}

buildBDD :: BExp -> [Index] -> BDD
buildBDD exp indexes = buildy exp 2 indexes
    where
        buildy :: BExp -> NodeId -> [Index] -> BDD
        buildy (Prim False) _ [] = (0, [])
        buildy (Prim True) _ [] = (1, [])

        buildy exp id (i:is) = (id, (id, (i, leftRoot, rightRoot)) : leftNodes ++ rightNodes)
            where
                leftId = 2 * id
                rightId = leftId + 1
                leftExp = restrict exp i False
                rightExp = restrict exp i True
                (leftRoot, leftNodes) = buildy leftExp leftId is
                (rightRoot, rightNodes) = buildy rightExp rightId is

------------------------------------------------------
-- PART IV

-- Pre: Each variable index in the BExp appears exactly once
--      in the Index list; there are no other elements
buildROBDD :: BExp -> [Index] -> BDD
buildROBDD 
  = undefined

------------------------------------------------------
-- Examples for testing...

b1, b2, b3, b4, b5, b6, b7, b8 :: BExp
b1 = Prim False
b2 = Not (And (IdRef 1) (Or (Prim False) (IdRef 2)))
b3 = And (IdRef 1) (Prim True)
b4 = And (IdRef 7) (Or (IdRef 2) (Not (IdRef 3)))
b5 = Not (And (IdRef 7) (Or (IdRef 2) (Not (IdRef 3))))
b6 = Or (And (IdRef 1) (IdRef 2)) (And (IdRef 3) (IdRef 4))
b7 = Or (Not (IdRef 3)) (Or (IdRef 2) (Not (IdRef 9)))
b8 = Or (IdRef 1) (Not (IdRef 1))

bdd1, bdd2, bdd3, bdd4, bdd5, bdd6, bdd7, bdd8 :: BDD
bdd1 = (0,[])
bdd2 = (2,[(4,(2,1,1)),(5,(2,1,0)),(2,(1,4,5))])
bdd3 = (5,[(5,(1,0,1))])
bdd4 = (2,[(2,(2,4,5)),(4,(3,8,9)),(8,(7,0,1)),(9,(7,0,0)),
           (5,(3,10,11)),(10,(7,0,1)),(11,(7,0,1))])
bdd5 = (3,[(4,(3,8,9)),(3,(2,4,5)),(8,(7,1,0)),(9,(7,1,1)),
           (5,(3,10,11)),(10,(7,1,0)),(11,(7,1,0))])
bdd6 = (2,[(2,(1,4,5)),(4,(2,8,9)),(8,(3,16,17)),(16,(4,0,0)),
           (17,(4,0,1)),(9,(3,18,19)),(18,(4,0,0)),(19,(4,0,1)),
           (5,(2,10,11)),(10,(3,20,21)),(20,(4,0,0)),(21,(4,0,1)),
           (11,(3,22,23)),(22,(4,1,1)),(23,(4,1,1))])
bdd7 = (6,[(6,(2,4,5)),(4,(3,8,9)),(8,(9,1,1)),(9,(9,1,0)),
           (5,(3,10,11)),(10,(9,1,1)),(11,(9,1,1))])
bdd8 = (2,[(2,(1,1,1))])


