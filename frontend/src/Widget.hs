module Widget (card, error, link, spinner) where

import qualified Data.Text as Text
import Reflex.Dom.Core hiding (link)
import qualified Route
import qualified Widget.Icon as Icon
import Prelude hiding (error)

spinner :: (DomBuilder t m) => m ()
spinner =
  elClass
    "div"
    ( Text.unwords
        [ "absolute",
          "right-1/2",
          "bottom-1/2",
          "transform",
          "translate-x-1/2",
          "translate-y-1/2"
        ]
    )
    $ elClass
      "div"
      ( Text.unwords
          [ "border-t-transparent",
            "border-solid",
            "animate-spin",
            "rounded-full",
            "border-primary",
            "border-4",
            "h-8",
            "w-8"
          ]
      )
      blank

error ::
  ( DomBuilder t m,
    PostBuild t m,
    Route.Set t m,
    Route.Ask t m
  ) =>
  Text.Text -> m ()
error msg = do
  elClass "div" "p-4"
    $ elClass
      "div"
      ( Text.unwords
          [ "alert",
            "alert-error",
            "alert-vertical",
            "sm:alert-horizontal",
            "shadow-lg"
          ]
      )
    $ do
      elClass "div" "flex items-center gap-2" $ do
        Icon.iconClass Icon.infoName mempty
        el "div" $ do
          elClass "h3" "font-bold" $ text "An error occurred "
          elClass "div" "text-xs" $ text msg
      el "div" $ do
        dyRoute <- Route.ask
        dyn_ $ ffor dyRoute $ \route ->
          Route.link (Route.Replace route) $ text "try again"

card :: (DomBuilder t m) => m a -> m a
card =
  elClass "div" "flex items-start md:h-full md:pt-[20vh]"
    . elClass
      "div"
      ( Text.unwords
          [ "flex",
            "flex-col",
            "md:rounded-lg",
            "md:bg-base-200",
            "md:max-w-md",
            "md:shadow-sm",
            "w-screen",
            "w-full",
            "mx-auto",
            "gap-4",
            "p-4"
          ]
      )

link :: (DomBuilder t m) => Text.Text -> m () -> m ()
link url = elAttr "a" ("class" =: "link" <> "href" =: url)
