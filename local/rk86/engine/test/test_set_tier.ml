module Tiers = Rk86_engine_check.Tier_check.Make (Rk86_engine.Cyclesim_engine)

let%expect_test "a switched engine sends what one of the new tier from boot sends" =
  Tiers.main ();
  [%expect
    {|
    full to console at 0: as from boot
    full to console at 1: as from boot
    full to console at 4: as from boot
    full to console at 5: as from boot
    full to console at 2000: as from boot
    full to console at 30000: as from boot
    full to console at 30002: as from boot
    full to console at 30004: as from boot
    full to console at 60100: as from boot
    full to console at 92772: as from boot
    full to console at 100001: as from boot
    full to console, three times over at 40000: as from boot
    full to full changes nothing: true
    console to full at 0: as from boot
    console to full at 1: as from boot
    console to full at 4: as from boot
    console to full at 5: as from boot
    console to full at 2000: as from boot
    console to full at 30000: as from boot
    console to full at 30002: as from boot
    console to full at 30004: as from boot
    console to full at 60100: as from boot
    console to full at 92772: as from boot
    console to full at 100001: as from boot
    console to full, three times over at 40000: as from boot
    console to console changes nothing: true
    |}]
