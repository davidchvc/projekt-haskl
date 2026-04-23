-- | Discovering @.test@ files and their companion @.in@\/@.out@ files.
module SOLTest.Discovery (discoverTests) where

import SOLTest.Types
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    listDirectory,
  )
import System.FilePath
  ( replaceExtension,
    takeBaseName,
    takeExtension,
    (</>),
  )

-- | Discover all @.test@ files in a directory.
--
-- When @recursive@ is 'True', subdirectories are searched recursively.
-- Returns a list of 'TestCaseFile' records, one per @.test@ file found.
-- The list is ordered by the file system traversal order (not sorted).
--


-- | Projde adresář a vrátí seznam testů. Rekurzivně prochází podadresáře,
-- pokud je to požadováno. Nejprve roztřídí položky na soubory a adresáře,
-- z .test souborů vytvoří TestCaseFile (s .in a .out), a pak rekurzí zpracuje
-- podadresáře.
discoverTests :: Bool -> FilePath -> IO [TestCaseFile]
discoverTests recursive dir = do
  entries <- listDirectory dir
  let fullPaths = map (dir </>) entries
  -- Rozdělíme na soubory a adresáře
  filesAndDirs <- mapM classify fullPaths
  let files = [p | (p, False) <- filesAndDirs]
      dirs = [p | (p, True) <- filesAndDirs]
  -- Zpracujeme .test soubory v aktuálním adresáři
  testFiles <- mapM findCompanionFiles (filter isTestFile files)
  -- Pokud rekurzivní, zpracujeme podadresáře
  subTests <-
    if recursive
      then concat <$> mapM (discoverTests True) dirs
      else return []
  return (testFiles ++ subTests)
  where
    classify path = do
      isDir <- doesDirectoryExist path
      return (path, isDir)
    isTestFile path = takeExtension path == ".test"

-- | Build a 'TestCaseFile' for a given @.test@ file path, checking for
-- companion @.in@ and @.out@ files in the same directory.
findCompanionFiles :: FilePath -> IO TestCaseFile
findCompanionFiles testPath = do
  let baseName = takeBaseName testPath
      inFile = replaceExtension testPath ".in"
      outFile = replaceExtension testPath ".out"
  hasIn <- doesFileExist inFile
  hasOut <- doesFileExist outFile
  return
    TestCaseFile
      { tcfName = baseName,
        tcfTestSourcePath = testPath,
        tcfStdinFile = if hasIn then Just inFile else Nothing,
        tcfExpectedStdout = if hasOut then Just outFile else Nothing
      }
