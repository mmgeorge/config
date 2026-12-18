package hire

import java.time.LocalDate

typealias InventoryFilter = (Equipment) -> Boolean

interface Lookup<in K, out V> {
    operator fun get(key: K): V?
}

class Inventory private constructor(
    private val items: Map<AssetTag, Equipment>
) : Lookup<AssetTag, Equipment>, Collection<Equipment> by items.values {
    override operator fun get(key: AssetTag): Equipment? = items[key]
    operator fun get(code: String): Equipment? = get(AssetTag.parse(code))

    fun find(member: Member, include: InventoryFilter = { true }): Sequence<Equipment> =
        asSequence().filter { item -> member canHire item && include(item) }

    inline fun <reified T : Equipment> ofType(): List<T> =
        filterIsInstance<T>().sortedBy { it.tag }

    class Builder internal constructor() {
        private val items = linkedMapOf<AssetTag, Equipment>()

        operator fun Equipment.unaryPlus() {
            require(tag !in items) { "Duplicate inventory tag $tag" }
            items[tag] = this
        }

        fun toolkit(code: String, name: String, rate: Money = Money(475)) {
            +Toolkit(AssetTag.parse(code), name, rate)
        }

        internal fun build(): Inventory = Inventory(items.toMap())
    }

    companion object {
        fun create(block: Builder.() -> Unit): Inventory = Builder().apply(block).build()
    }
}

@DslMarker
annotation class RosterScope

@RosterScope
class MaintenancePlan {
    data class Closure(val tag: AssetTag, val period: Period, val reason: String)

    private val closures = mutableMapOf<AssetTag, MutableList<Closure>>()

    fun block(item: Equipment, period: Period, reason: String) {
        require(reason.isNotBlank())
        val history = closures.getOrPut(item.tag) { mutableListOf() }
        history += Closure(item.tag, period, reason)
    }

    fun block(item: Equipment, day: LocalDate, reason: String) =
        block(item, Period(day, day.plusDays(1)), reason)

    fun firstConflict(item: Equipment, period: Period): Closure? =
        closures[item.tag]
            ?.asSequence()
            ?.filter { it.period overlaps period }
            ?.minByOrNull { it.period.start }
}

fun maintenance(block: MaintenancePlan.() -> Unit) = MaintenancePlan().apply(block)
