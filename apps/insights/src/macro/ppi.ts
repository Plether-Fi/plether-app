// Each entry maps a stable report ID to [BLS commodity code, display label].
// Codes join the Group and Item columns, preserving leading zeros. These
// groups describe the publication tables, not a way to add up price changes.
export const finalDemand = {
  goods: ['FD41', 'Goods'],
  services: ['FD42', 'Services'],
  construction: ['FD43', 'Construction'],
} as const

export const finalDetails = {
  goods: {
    foods: ['FD411', 'Foods'],
    energy: ['FD412', 'Energy'],
    otherGoods: ['FD413', 'Goods less foods and energy'],
  },
  otherGoods: {
    consumerGoods: ['FD41311', 'Consumer goods less foods and energy'],
    equipment: ['FD41312', 'Private capital equipment'],
    governmentGoods: ['FD4132', 'Government purchases, less foods and energy'],
    exports: ['FD4133', 'Exports less foods and energy'],
  },
  services: {
    trade: ['FD423', 'Trade margins'],
    transport: ['FD422', 'Transportation and warehousing'],
    otherServices: ['FD421', 'Other services'],
  },
  trade: {
    consumerTrade: ['FD42311', 'Trade in personal consumption goods'],
    equipmentTrade: ['FD42312', 'Trade in private capital equipment'],
    governmentTrade: ['FD4232', 'Trade in government purchases'],
    exportTrade: ['FD4233', 'Trade in exports'],
  },
  transport: {
    passengers: ['FD4221', 'Passenger transportation'],
    freight: ['FD4222', 'Freight and warehousing'],
  },
  otherServices: {
    consumerServices: ['FD42111', 'Other consumer services'],
    investmentServices: ['FD42112', 'Other private capital investment services'],
    governmentServices: ['FD4212', 'Other government services'],
    exportServices: ['FD4213', 'Other service exports'],
  },
  construction: {
    privateConstruction: ['FD431', 'Private capital investment'],
    governmentConstruction: ['FD432', 'Government construction'],
  },
} as const

export const finalExclusions = {
  exFoodEnergy: ['FD49104', 'Less foods and energy'],
  exFoodEnergyTrade: ['FD49116', 'Less foods, energy and trade services'],
  exTrade: ['FD49108', 'Less trade services'],
  servicesExTrade: ['FD49113', 'Services less trade'],
} as const

// Intermediate indexes each have their own base. Keep them out of final demand.
export const intermediateDemand = {
  processed: ['ID61', 'Processed goods'],
  unprocessed: ['ID62', 'Unprocessed goods'],
  inputServices: ['ID63', 'Services for intermediate demand'],
  inputConstruction: ['ID64', 'Construction for intermediate demand'],
} as const

export const inputDetails = {
  processed: {
    processedFoods: ['ID69112', 'Processed foods and feeds'],
    processedEnergy: ['ID69113', 'Processed energy goods'],
    processedOther: ['ID69115', 'Processed materials less foods and energy'],
  },
  unprocessed: {
    rawFoods: ['ID621', 'Unprocessed foods and feeds'],
    rawEnergy: ['ID69212', 'Unprocessed energy materials'],
    rawOther: ['ID69216', 'Unprocessed nonfood materials less energy'],
  },
  inputServices: {
    inputTrade: ['ID633', 'Intermediate trade margins'],
    inputTransport: ['ID632', 'Intermediate transport and warehousing'],
    inputOther: ['ID631', 'Other intermediate services'],
  },
} as const

// Selected Table 2 products. Monthly adjustment status comes from each
// release, since the same product can switch between SA and NSA.
export const producerProducts = {
  foods: {
    vegetables: ['0113', 'Fresh and dry vegetables'],
    fruit: ['0111', 'Fresh fruits and melons'],
    grains: ['012', 'Grains'],
    eggs: ['017107', 'Eggs for fresh use'],
    beef: ['022101', 'Beef and veal'],
    pork: ['022104', 'Pork'],
    chicken: ['022203', 'Processed young chickens'],
    dairy: ['023', 'Dairy products'],
    coffee: ['026301', 'Roasted coffee'],
  },
  energy: {
    gasoline: ['0571', 'Gasoline'],
    diesel: ['057303', 'No. 2 diesel fuel'],
    heatingOil: ['057302', 'Home heating oil and distillates'],
    electricity: ['0541', 'Residential electricity'],
    naturalGas: ['0551', 'Residential natural gas'],
    gasLiquids: ['0532', 'Natural gas liquids'],
  },
  otherGoods: {
    industrialChemicals: ['061', 'Industrial chemicals'],
    pharmaceuticals: ['0638', 'Pharmaceutical preparations'],
    steelScrap: ['1012', 'Iron and steel scrap'],
    agriculturalMachinery: ['111', 'Agricultural machinery and equipment'],
    constructionMachinery: ['112', 'Construction machinery and equipment'],
    computers: ['115', 'Computers and computer equipment'],
    electronics: ['1178', 'Electronic components and accessories'],
    appliances: ['124', 'Household appliances'],
    cars: ['141101', 'Passenger cars'],
    lightTrucks: ['141105', 'Light motor trucks'],
    vehicleParts: ['1412', 'Motor vehicle parts'],
    aircraft: ['1421', 'Aircraft'],
  },
  trade: {
    fuelMargins: ['58F', 'Fuel and lubricant retail margins'],
    foodRetail: ['581', 'Food and alcohol retail margins'],
    carRetail: ['586101', 'Automobile retail margins (partial)'],
    buildingRetail: ['58D', 'Hardware and building supply retail margins'],
    equipmentWholesale: ['571104', 'Professional and commercial equipment wholesale margins'],
    machineryWholesale: ['571103', 'Machinery and vehicle wholesale margins'],
    partsWholesale: ['571102', 'Machinery parts and supplies wholesale margins'],
    foodWholesale: ['578', 'Food and alcohol wholesale margins'],
  },
  transport: {
    airPassengers: ['3022', 'Airline passenger services'],
    truckFreight: ['3012', 'Truck freight'],
    railFreight: ['3011', 'Rail freight and mail'],
    airFreight: ['3014', 'Air freight'],
    courier: ['3016', 'Courier, messenger and postal services'],
  },
  otherServices: {
    portfolio: ['402', 'Portfolio management'],
    securities: ['401', 'Securities brokerage, dealing and advice'],
    healthInsurance: ['411103', 'Health and medical insurance'],
    propertyInsurance: ['411104', 'Property and casualty insurance'],
    accommodation: ['5311', 'Traveler accommodation'],
    carRental: ['441', 'Passenger car rental'],
    physician: ['511101', 'Physician care'],
    outpatient: ['511104', 'Hospital outpatient care'],
    inpatient: ['512101', 'Hospital inpatient care'],
    homeCare: ['511103', 'Home health and hospice care'],
    nursing: ['512102', 'Nursing home care'],
    dental: ['511105', 'Dental care'],
  },
} as const

type ChildIds<T> = { [K in keyof T]: keyof T[K] }[keyof T]
export type FinalDemandId = keyof typeof finalDemand | ChildIds<typeof finalDetails> | keyof typeof finalExclusions
export type InputId = keyof typeof intermediateDemand | ChildIds<typeof inputDetails>
export type ProductId = ChildIds<typeof producerProducts>

// Table A contains these ten monthly rates for the last thirteen months.
export const revisionSeries = {
  headline: ['FD4', 'Final demand'],
  exFoodEnergyTrade: finalExclusions.exFoodEnergyTrade,
  goods: finalDemand.goods,
  ...finalDetails.goods,
  services: finalDemand.services,
  ...finalDetails.services,
} as const
export type RevisionId = keyof typeof revisionSeries

const { otherServices, transport } = producerProducts
export const serviceWatch = {
  inpatient: otherServices.inpatient,
  outpatient: otherServices.outpatient,
  physician: otherServices.physician,
  homeCare: otherServices.homeCare,
  nursing: otherServices.nursing,
  airPassengers: transport.airPassengers,
  accommodation: otherServices.accommodation,
  portfolio: otherServices.portfolio,
} as const
