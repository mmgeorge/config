/// Preorder intake, produce reservations and pickup manifests.
library market_preorders;

export 'src/catalogue.dart';
export 'src/orders.dart';
export 'src/stock.dart'
    show Stockroom, Shortage;
export 'src/desk.dart'
    show MarketDesk, DispatchResult, MarketEvent;
export 'src/packing.dart'
    show PackingList, StallSheet, PickupSummary;
export 'src/intake.dart'
    show requests, decodeRequest;
