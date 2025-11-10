{-
No código em oz, é necessario o uso das variaveis dataflow para a modifcação das arvores,
já que sua definição não possui o 'x' e 'y' (mais especificamente na função addxy),
assim, para "burlar" decidi modificar a definição de arvore, adicionando os campos x e y.
Assim, podemos apenas no depthfirst ja fazer todo o calculo e alocação dos valores.
-}
data Tree = Tree { 
    key :: Char, 
    val :: Int, 
    x :: Int, 
    y :: Int, 
    left :: Tree, 
    right :: Tree 
} | Leaf deriving (Show,Eq  )

tree = Tree {
    key = 'a',
    val = 111,
    x = 0,
    y = 0,
    left = Tree{
        key = 'b',
        val =  55,
        x = 0,
        y = 0,
        left = Tree{
            key = 'x',
            val = 100,
            x = 0,
            y= 0,
            left = Tree{
                key = 'z',
                val = 56,
                x = 0,
                y= 0,
                left = Leaf,
                right = Leaf
            },
            right = Tree{
                key = 'y',
                val = 105,
                x = 0,
                y = 0,
                left = Leaf,
                right = Tree{
                    key = 'r',
                    val = 77,
                    x = 0,
                    y = 0,
                    left = Leaf,
                    right = Leaf
                }
            }
        },
        right = Tree{
            key = 'd',
            val = 119,
            x = 0,
            y = 0,
            left = Tree{
                key = 'g',
                val = 44,
                x = 0,
                y = 0,
                left = Leaf,
                right = Leaf
            },
            right = Tree{
                key = 'h',
                val = 50,
                x = 0,
                y = 0,
                left = Tree{
                    key = 'i',
                    val =   5,
                    x = 0,
                    y = 0,
                    left = Leaf,
                    right = Leaf
                },
                right = Tree{
                    key = 'j',
                    val = 6,
                    x = 0,
                    y = 0,
                    left = Leaf,
                    right = Leaf
                }
            }
        }
    },
    right = Tree{
        key = 'e',
        val = 133,
        x = 0,
        y = 0,
        left = Leaf,
        right = Leaf
    }
}
scale :: Int
scale = 30
depthfirst :: Tree -> Int -> Int -> (Tree,Int)
depthfirst Leaf _ leftlim = (Leaf,leftlim)
depthfirst tree level leftlim
            | left tree == Leaf && right tree == Leaf =
                let xpos = leftlim
                    ypos = scale * level
                in (Tree (key tree) (val tree) xpos ypos Leaf Leaf, xpos)
            | left tree /= Leaf && right tree == Leaf =
                let (new_left, rightlimleft) = depthfirst (left tree) (level + 1) leftlim
                    xpos = x new_left
                    ypos = scale * level
                in (Tree (key tree) (val tree) xpos ypos new_left Leaf, rightlimleft)
            | left tree == Leaf && right tree /= Leaf =
                let (new_right, rightlimright) = depthfirst (right tree) (level + 1) leftlim
                    xpos = x new_right
                    ypos = scale * level
                in (Tree (key tree) (val tree) xpos ypos Leaf new_right, rightlimright)
            | otherwise =
                let (new_Left, rightLimLeft) = depthfirst (left tree) (level + 1) leftlim
                    rLeftLim = rightLimLeft + scale
                    (new_Right, rightLimRight) = depthfirst (right tree) (level + 1) rLeftLim
                    xpos = (x new_Left + x new_Right) `div` 2
                    ypos = scale * level
                in (Tree (key tree) (val tree) xpos ypos new_Left new_Right, rightLimRight)

main :: IO()
main = do
    let (arvResult,rightLimFinal) = depthfirst tree 0 0
    print arvResult
