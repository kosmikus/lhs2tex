% - - - - - - - - - - - - - - - = - - - - - - - - - - - - - - - - - - - - - - -
\subsubsection{Program version information}
% - - - - - - - - - - - - - - - = - - - - - - - - - - - - - - - - - - - - - - -

> module Version where
>
> import FileNameUtils
> import Data.List
> import Data.Version             (  showVersion, versionBranch )
> import System.Info
>
> import qualified Paths_lhs2tex as Paths
>
> version                       :: String
> version                       =  showVersion Paths.version
> numversion                    :: Int
> numversion                    =  sum (zipWith (*) [100,1] (versionBranch Paths.version))

Used internally to distinguish prereleases.

> pre                           :: Int
> pre                           =  1

> isWindows :: Bool
> isWindows = "win" `isPrefixOf` os || "Win" `isPrefixOf` os

% - - - - - - - - - - - - - - - = - - - - - - - - - - - - - - - - - - - - - - -
\subsubsection{Search path}
% - - - - - - - - - - - - - - - = - - - - - - - - - - - - - - - - - - - - - - -

|Paths.getDataDir| is where the library files were installed, unless the
environment variable |lhs2tex_datadir| says otherwise.

> searchPath                    :: IO [FilePath]
> searchPath                    =  fmap searchPathWith Paths.getDataDir
>
> searchPathWith                :: FilePath -> [FilePath]
> searchPathWith stydir         =  "." :
>                                  [  deep (joinPath (env "HOME" : [p ++ x]))
>                                  |  p <- ["","."]
>                                  ,  x <- lhs2TeXNames
>                                  ] ++
>                                  [deep (joinPath [env "LHS2TEX"])] ++
>                                  [deep stydir] ++
>                                  [  deep (path [dir])
>                                  |  dir  <-  lhs2TeXNames
>                                  ,  path <-  if isWindows then [] else
>                                              [\x -> absPath (joinPath $ ["usr","local","share"] ++ x)
>                                              ,\x -> absPath (joinPath $ ["usr","local","lib"] ++ x)
>                                              ,\x -> absPath (joinPath $ ["usr","share"] ++ x)
>                                              ,\x -> absPath (joinPath $ ["usr","lib"] ++ x)
>                                              ]
>                                  ]
>
> lhs2TeXNames                  :: [FilePath]
> lhs2TeXNames                  =  ["lhs2tex-" ++ version
>                                  ,"lhs2tex"
>                                  ,"lhs2TeX"
>                                  ]
