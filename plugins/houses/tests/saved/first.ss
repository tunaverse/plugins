#!tuna
(import (tuna) (houses list))

(houses/list:show-view! 'kept)
(houses/list:sort-descending! 'built)
(houses/list:set-columns! '(built price address))
