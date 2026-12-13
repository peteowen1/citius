# citius (development)

* Removed the exported function `blend_aging()`. It had no caller in any repo, and its documentation described a band-by-band weight that the code never applied (it used one flat weight).
