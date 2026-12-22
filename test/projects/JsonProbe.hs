module JsonProbe where
import Lib.JSON

main = do
  let dataSet = readJSON "input.json" "{\"xs\":[true,2.5e2,123456789012345678901,\"\\u03bb\"],\"b\":null}"
  print (jsLookup dataSet ["xs","0"])
  print (jsLookup dataSet ["xs","1"])
  print (jsLookup dataSet ["xs","2"])
  print (jsLookup dataSet ["xs","3"])
  print (jsFind dataSet (JsString "absent") ["missing"])
  print (case parseJSON "invalid" "[1,]" of { Left _ -> True; Right _ -> False })
