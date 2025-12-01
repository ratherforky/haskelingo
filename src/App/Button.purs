module App.Button where

import Prelude

import Halogen (Component, ComponentHTML, HalogenM)
import Halogen as H
import Halogen.HTML as HTML
import Halogen.HTML.Events as Event

type State
  = { count :: Int }

data Action
  = Increment
  | Decrement

component :: forall q i o m. Component q i o m
component =
  H.mkComponent
    { initialState: \_ -> { count: 0 }
    , render
    , eval: H.mkEval H.defaultEval{ handleAction = handleAction }
    }

render :: forall cs m. State -> ComponentHTML Action cs m
render state =
  HTML.div_
    [ HTML.p_
        [ HTML.text $ "The count is " <> show state.count ]
    , HTML.button
        [ Event.onClick \_ -> Increment ]
        [ HTML.text "+" ]
    , HTML.button
        [ Event.onClick \_ -> Decrement ]
        [ HTML.text "-"
        , HTML.text "More text"
        ]
    ]


handleAction :: forall cs o m. Action → HalogenM State Action cs o m Unit
handleAction = case _ of
  Increment -> H.modify_ \st -> st { count = st.count + 1 }
  Decrement -> H.modify_ \st -> st { count = st.count - 1 }
