-- 1 task
t1 = snd (fst ((1, 'a'), "abc"))

-- 2 task
-- 2.1
t2_1 = head (tail ['a', 'b', 'c'])

-- 2.2
t2_2 = head (tail(head [['a', 'b'], ['c','d']]))

-- 2.3
t2_3 = head (tail (head (tail [['a', 'c', 'd'], ['a','b']])))

-- 2.4
t2_4 = head (head (tail [['a','d'], ['b', 'c']]))

-- 3 task 
odd1 = [x | x <- [1..20], x `mod` 2 > 0]

odd2 = filter odd [20..40]

odd3 = [x | x <- [40..60], odd x]

-- 4 task

triangularNums = [n * (n + 1) `div` 2 | n <- [1..50]]

-- 5 task
pyramidalNums = [n * (n + 1) * (n + 2) `div` 6 | n <- [50..100]]

main = do
  print t1

  print t2_1
  print t2_2
  print t2_3
  print t2_4

  print odd1
  print odd2
  print odd3

  print triangularNums

  print pyramidalNums