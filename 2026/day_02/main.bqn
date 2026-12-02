input ← ⊑•FLines "input"
Parse ← { 'r': 0; 'o': 1; 'y': 2; 'g': 3; 'b': 4; 5 }
Dist  ← { 1 + 6 | 𝕩 + 5 - 𝕨 }

Task_one ← {⊑+˝Dist˝˘2 ↕ 0 ∾ Parse¨𝕩}
Task_two ← {(6 × ≠𝕩) - ⌈´{6 | 6 - 𝕩}∘Parse¨𝕩}

_PrintTimed ← {
    start ← •MonoTime @
    res ← 𝔽 𝕩
    time ← ⌊1e3 × (•MonoTime @) - start
    •Out (•Fmt time) ∾ " " ∾ •Fmt res
}

Task_one _PrintTimed input
Task_two _PrintTimed input
