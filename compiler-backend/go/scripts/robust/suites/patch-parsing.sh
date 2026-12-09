# parsing's tests read $HOME through node-process's lookupEnv, which has no Go foreign, in one
# String.Replace example. The replacement looks the variable up in a fixed environment holding
# HOME, the same on both backends. Its bower.json also lacks the assert its tests import.
sed -i '' '/^import Node.Process (lookupEnv)$/d' Test/Main.purs
printf '\nlookupEnv :: String -> Effect (Maybe String)\nlookupEnv name = pure (if name == "HOME" then Just "/home/suite" else Nothing)\n' >>Test/Main.purs
grep -vx 'node-process' ../deps >../deps.patched && mv ../deps.patched ../deps
echo assert >>../deps
