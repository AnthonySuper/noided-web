{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Noided.Pathname.Internal.RouterSpec (spec) where

import Data.Dependent.Sum (DSum (..))
import Data.Either (isRight)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Type.Equality
import Noided.Pathname.Internal.PathCaptures
import Noided.Pathname.Internal.PathTemplate
import Noided.Pathname.Internal.PieceTemplate
import Noided.Pathname.Internal.RouteParams
import Noided.Pathname.Internal.Router
import Noided.Pathname.Internal.SpecGen
import Optics.Core (toListOf)
import Test.Hspec
import Test.QuickCheck (Gen, elements, forAll)
import Test.Inspection

data RoutedShowConst t captures where
  RoutedShowConst ::
    forall captures t.
    (Show (RouteParams captures), Eq (RouteParams captures), KnownPathCaptures captures) =>
    t ->
    RoutedShowConst t captures

deriving instance (Show t) => Show (RoutedShowConst t captures)

deriving instance (Eq t) => Eq (RoutedShowConst t captures)

data RoutedResult t where
  RouteResult ::
    RouteParams captures ->
    RoutedShowConst t captures ->
    RoutedResult t

instance (Show t) => Show (RoutedResult t) where
  showsPrec d (RouteResult rp rcs@(RoutedShowConst _)) =
    showParen (d > 10) $
      showString "RouteResult "
        . showsPrec 11 rp
        . showString " "
        . showsPrec 11 rcs

instance (Eq t) => Eq (RoutedResult t) where
  (RouteResult rp rcs@(RoutedShowConst @captures _)) == (RouteResult rp' rcs'@(RoutedShowConst @captures' _)) =
    case testEquality (pathCaptureSing @captures) (pathCaptureSing @captures') of
      Nothing -> False
      Just Refl -> rp == rp' && rcs == rcs'

routedResult :: RouteMatch (RoutedShowConst t) -> RoutedResult t
routedResult (RouteMatched caps t) = RouteResult caps t

singleRouterSpec :: Spec
singleRouterSpec = describe "a singleton router" $ do
  let routedVal = RoutedShowConst (1 :: Int)
  let router = singletonRouter (StaticPiece "users" :/ capPiece @Int :/ PathEnd) routedVal
  it "returns nothing if given empty path" $
    fmap routedResult (firstRouterMatch [] router) `shouldBe` Nothing
  it "returns a correct value if present" $
    fmap routedResult (firstRouterMatch ["users", "1"] router) `shouldBe` Just (RouteResult (1 :-$ RPNil) routedVal)
  it "returns a correct value if present with trailing slash" $
    fmap routedResult (firstRouterMatch ["users", "5", ""] router) `shouldBe` Just (RouteResult (5 :-$ RPNil) routedVal)

multipleStaticRoutesSpec :: Spec
multipleStaticRoutesSpec = describe "multiple static routes" $ do
  let aboutVal = RoutedShowConst ("about" :: String)
  let contactVal = RoutedShowConst ("contact" :: String)
  let homeVal = RoutedShowConst ("home" :: String)
  let router =
        singletonRouter (StaticPiece "about" :/ PathEnd) aboutVal
          <> singletonRouter (StaticPiece "contact" :/ PathEnd) contactVal
          <> singletonRouter PathEnd homeVal
  it "matches home route" $
    fmap routedResult (firstRouterMatch [] router) `shouldBe` Just (RouteResult RPNil homeVal)
  it "matches about route" $
    fmap routedResult (firstRouterMatch ["about"] router) `shouldBe` Just (RouteResult RPNil aboutVal)
  it "matches contact route" $
    fmap routedResult (firstRouterMatch ["contact"] router) `shouldBe` Just (RouteResult RPNil contactVal)
  it "returns nothing for unknown route" $
    fmap routedResult (firstRouterMatch ["unknown"] router) `shouldBe` Nothing

multipleDynamicRoutesSpec :: Spec
multipleDynamicRoutesSpec = describe "multiple dynamic routes" $ do
  let userVal = RoutedShowConst ("user" :: String)
  let postVal = RoutedShowConst ("post" :: String)
  let router =
        singletonRouter (StaticPiece "users" :/ capPiece @Int :/ PathEnd) userVal
          <> singletonRouter (StaticPiece "posts" :/ capPiece @Int :/ PathEnd) postVal
  it "matches user route" $
    fmap routedResult (firstRouterMatch ["users", "42"] router) `shouldBe` Just (RouteResult (42 :-$ RPNil) userVal)
  it "matches post route" $
    fmap routedResult (firstRouterMatch ["posts", "100"] router) `shouldBe` Just (RouteResult (100 :-$ RPNil) postVal)
  it "returns nothing for invalid capture" $
    fmap routedResult (firstRouterMatch ["users", "invalid"] router) `shouldBe` Nothing

mixedRoutesSpec :: Spec
mixedRoutesSpec = describe "mixed static and dynamic routes" $ do
  let usersIndexVal = RoutedShowConst ("users_index" :: String)
  let userShowVal = RoutedShowConst ("user_show" :: String)
  let userEditVal = RoutedShowConst ("user_edit" :: String)
  let router =
        singletonRouter (StaticPiece "users" :/ PathEnd) usersIndexVal
          <> singletonRouter (StaticPiece "users" :/ capPiece @Int :/ PathEnd) userShowVal
          <> singletonRouter (StaticPiece "users" :/ capPiece @Int :/ StaticPiece "edit" :/ PathEnd) userEditVal
  it "matches users index" $
    fmap routedResult (firstRouterMatch ["users"] router) `shouldBe` Just (RouteResult RPNil usersIndexVal)
  it "matches user show" $
    fmap routedResult (firstRouterMatch ["users", "42"] router) `shouldBe` Just (RouteResult (42 :-$ RPNil) userShowVal)
  it "matches user edit" $
    fmap routedResult (firstRouterMatch ["users", "42", "edit"] router) `shouldBe` Just (RouteResult (42 :-$ RPNil) userEditVal)

crudRoutesSpec :: Spec
crudRoutesSpec = describe "CRUD-style routes" $ do
  let indexVal = RoutedShowConst ("index" :: String)
  let newVal = RoutedShowConst ("new" :: String)
  let showVal = RoutedShowConst ("show" :: String)
  let editVal = RoutedShowConst ("edit" :: String)
  let router =
        singletonRouter (StaticPiece "resources" :/ PathEnd) indexVal
          <> singletonRouter (StaticPiece "resources" :/ StaticPiece "new" :/ PathEnd) newVal
          <> singletonRouter (StaticPiece "resources" :/ capPiece @Int :/ PathEnd) showVal
          <> singletonRouter (StaticPiece "resources" :/ capPiece @Int :/ StaticPiece "edit" :/ PathEnd) editVal
  it "matches index" $
    fmap routedResult (firstRouterMatch ["resources"] router) `shouldBe` Just (RouteResult RPNil indexVal)
  it "matches new" $
    fmap routedResult (firstRouterMatch ["resources", "new"] router) `shouldBe` Just (RouteResult RPNil newVal)
  it "matches show" $
    fmap routedResult (firstRouterMatch ["resources", "123"] router) `shouldBe` Just (RouteResult (123 :-$ RPNil) showVal)
  it "matches edit" $
    fmap routedResult (firstRouterMatch ["resources", "123", "edit"] router) `shouldBe` Just (RouteResult (123 :-$ RPNil) editVal)
  it "prefers static 'new' over dynamic capture" $
    fmap routedResult (firstRouterMatch ["resources", "new"] router) `shouldBe` Just (RouteResult RPNil newVal)

overlapRoutesSpec :: Spec
overlapRoutesSpec = describe "overlapping static and dynamic routes" $ do
  let staticVal = RoutedShowConst ("static" :: String)
      dynamicVal = RoutedShowConst ("dynamic" :: String)
      router =
        singletonRouter (StaticPiece "match" :/ PathEnd) staticVal
          <> singletonRouter (capPiece @Text :/ PathEnd) dynamicVal
  it "prefers static piece over dynamic capture when both match" $
    fmap routedResult (firstRouterMatch ["match"] router) `shouldBe` Just (RouteResult RPNil staticVal)
  it "still matches dynamic capture when static doesn't match" $
    fmap routedResult (firstRouterMatch ["other"] router) `shouldBe` Just (RouteResult ("other" :-$ RPNil) dynamicVal)

multiCaptureSpec :: Spec
multiCaptureSpec = describe "multiple captures in a route" $ do
  let pathTemplate = StaticPiece "users" :/ capPiece @Int :/ StaticPiece "posts" :/ capPiece @Int :/ PathEnd
      nestedVal = RoutedShowConst ("nested" :: String)
      router = singletonRouter pathTemplate nestedVal
  it "matches with two captures" $
    isJust (firstRouterMatch ["users", "5", "posts", "42"] router) `shouldBe` True
  it "returns nothing for partial match" $
    isNothing (firstRouterMatch ["users", "5", "posts"] router) `shouldBe` True
  it "returns both captures" $
    -- The params are built without parentheses on purpose: ':-$' has to be
    -- right associative for this to typecheck at all.
    fmap routedResult (firstRouterMatch ["users", "5", "posts", "42"] router)
      `shouldBe` Just (RouteResult (5 :-$ 42 :-$ RPNil) nestedVal)

threeCaptureSpec :: Spec
threeCaptureSpec = describe "three captures in a route" $ do
  -- The params below are written without parentheses on purpose: ':-$' has to
  -- be right associative for any of this to typecheck.
  let pathTemplate =
        StaticPiece "orgs"
          :/ capPiece @Int
          :/ StaticPiece "users"
          :/ capPiece @Text
          :/ StaticPiece "posts"
          :/ capPiece @Int
          :/ PathEnd
      deepVal = RoutedShowConst ("deep" :: String)
      router = singletonRouter pathTemplate deepVal
      params = 7 :-$ "a/b" :-$ 42 :-$ RPNil
      url = usePathTemplateParams pathTemplate params
  it "returns all three captures" $
    fmap routedResult (firstRouterMatch ["orgs", "7", "users", "ann", "posts", "42"] router)
      `shouldBe` Just (RouteResult (7 :-$ "ann" :-$ 42 :-$ RPNil) deepVal)
  it "escapes the captures it generates" $
    url `shouldBe` "/orgs/7/users/a%2Fb/posts/42/"
  it "routes the url the template generates" $
    fmap routedResult (firstRouterMatch (splitPathPieces url) router)
      `shouldBe` Just (RouteResult params deepVal)

-- | A route that only knows how to check the params it was matched with.
--
-- This lets a property compare the params the router produced against the ones
-- it was generated from, without needing to get a 'Show' or 'Eq' dictionary out
-- of the existential in 'RouteMatch'.
newtype CheckParams caps = CheckParams (RouteParams caps -> Bool)

-- | Mangle a URL's pieces into something near, but usually not equal to, a
-- match: the interesting disagreements between the two matchers are all about
-- what is left over at the end of the path.
mangle :: [Text] -> Gen [Text]
mangle pieces =
  elements
    [ pieces,
      pieces <> [""],
      pieces <> ["", ""],
      pieces <> ["", "junk"],
      pieces <> ["junk"],
      drop 1 pieces,
      take (length pieces - 1) pieces
    ]

matcherAgreementSpec :: Spec
matcherAgreementSpec = describe "matchPathTemplate agrees with the router" $ do
  it "routes the url a template generates, with the same params" $
    forAll genSomeRoute $ \(SomeRoute template params) ->
      let router = singletonRouter template (CheckParams (== params))
          pieces = splitPathPieces (usePathTemplateParams template params)
       in case firstRouterMatch pieces router of
            Nothing -> expectationFailure $ "no route matched " <> show pieces
            Just (RouteMatched matched (CheckParams check)) ->
              check matched `shouldBe` True
  it "succeeds exactly when the router matches" $
    forAll genSomeRoute $ \(SomeRoute template params) ->
      forAll (mangle (splitPathPieces (usePathTemplateParams template params))) $ \pieces ->
        let router = singletonRouter template (CheckParams (const True))
         in isRight (matchPathTemplate pieces template)
              `shouldBe` isJust (firstRouterMatch pieces router)

edgeCasesSpec :: Spec
edgeCasesSpec = describe "edge cases" $ do
  let rootVal = RoutedShowConst ("root" :: String)
  let router = singletonRouter PathEnd rootVal
  it "matches empty path" $
    fmap routedResult (firstRouterMatch [] router) `shouldBe` Just (RouteResult RPNil rootVal)
  it "matches path with single empty string" $
    fmap routedResult (firstRouterMatch [""] router) `shouldBe` Just (RouteResult RPNil rootVal)
  it "returns nothing for non-empty path" $
    fmap routedResult (firstRouterMatch ["something"] router) `shouldBe` Nothing

routerRoutesSpec :: Spec
routerRoutesSpec = describe "routerRoutes" $ do
  let router =
        singletonRouter (StaticPiece "users" :/ PathEnd) (RoutedShowConst ("users_index" :: String))
          <> singletonRouter (StaticPiece "users" :/ capPiece @Int :/ PathEnd) (RoutedShowConst "user_show")
          <> singletonRouter PathEnd (RoutedShowConst "root")
      routedValue :: DSum PathTemplate (RoutedShowConst String) -> String
      routedValue (_ :=> RoutedShowConst t) = t
  it "folds over every route in the same order as routerToRoutes" $
    map routedValue (toListOf routerRoutes router) `shouldBe` map routedValue (routerToRoutes router)
  it "visits every route" $
    length (toListOf routerRoutes router) `shouldBe` 3

expectPassInspection :: Result -> Expectation
expectPassInspection a = a `shouldSatisfy` passedInspection
  where
    passedInspection (Success _) = True
    passedInspection _ = False

inspectionSpec :: Spec
inspectionSpec = describe "inspection tests" $ do
  it "does not use runtime proofs" $
    expectPassInspection inspectFoldrCaptureMapErasesProof
  return ()

spec :: Spec
spec = do
  singleRouterSpec
  multipleStaticRoutesSpec
  multipleDynamicRoutesSpec
  mixedRoutesSpec
  crudRoutesSpec
  overlapRoutesSpec
  multiCaptureSpec
  threeCaptureSpec
  matcherAgreementSpec
  edgeCasesSpec
  routerRoutesSpec
  inspectionSpec
  return ()
