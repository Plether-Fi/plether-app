# Input: an ECS task definition (inner object); --arg container NAME.
# Output: a non-secret mode name. Kernel v4 requires explicit dual-independent verification.
def checked:
  if . then true else error("Unsafe AA RPC mode, chain, or secret references") end;
def envvalues($name): [(.environment // [])[] | select(.name == $name) | .value];
def secretvalues($name): [(.secrets // [])[] | select(.name == $name) | .valueFrom];
.family as $family
| [.containerDefinitions[] | select(.name == $container)] as $containers
| ($containers | length == 1 | checked) as $one
| $containers[0]
| envvalues("AA_RPC_MODE") as $modes
| ($modes | length <= 1 | checked) as $unique
| ($modes[0] // "dual-independent") as $mode
| secretvalues("PERPS_RPC_URL") as $primary
| envvalues("AA_KERNEL_PROFILE_JSON") as $kernel_profiles
| secretvalues("AA_RECONCILER_SECONDARY_RPC_URL") as $legacy_verification
| secretvalues("AA_SECURITY_RPC_URL") as $kernel_verification
| (($kernel_profiles | length) == 1
   and (
     (($family | type == "string" and startswith("plether-mainnet")) and envvalues("PERPS_CHAIN_ID") == ["42161"])
     or (($family | type == "string" and startswith("plether-sepolia")) and envvalues("PERPS_CHAIN_ID") == ["421614"])
   )
   and ($legacy_verification | length) == 0
   and $mode == "dual-independent"
   and ($primary | length) == 1
   and ($kernel_verification | length) == 1
   and $primary[0] != $kernel_verification[0]
   | checked) as $ok
| $mode
