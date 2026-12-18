package hire

import java.time.LocalDate
import java.time.temporal.ChronoUnit

fun interface Tariff {
    fun charge(item: Equipment, period: Period): Money

    companion object {
        /** Each complete week costs five days, including the last two days free. */
        val Weekly = Tariff { item, period ->
            val weeks = period.days / 7
            val remainder = (period.days % 7).coerceAtMost(5L)
            item.dailyRate * (weeks * 5 + remainder)
        }

        val Daily = Tariff { item, period -> item.dailyRate * period.days }
    }
}

sealed interface Condition {
    data object Clear : Condition
    data class Damaged(val note: String) : Condition {
        init {
            require(note.isNotBlank())
        }
    }
}

sealed class Stage {
    data object Reserved : Stage()
    data class Out(val collected: LocalDate, val clerk: String) : Stage()
    data class Returned(val date: LocalDate, val condition: Condition, val lateFee: Money) : Stage()
    data class Cancelled(val reason: String) : Stage()
}

data class Hire(
    val number: Int,
    val item: Equipment,
    val member: Member,
    val period: Period,
    val fee: Money,
    val stage: Stage = Stage.Reserved
) {
    val active: Boolean get() = stage is Stage.Out || stage == Stage.Reserved
    val total: Money get() = fee + ((stage as? Stage.Returned)?.lateFee ?: Money.ZERO)
}

sealed interface Availability {
    data object Available : Availability
    data class LicenceRequired(val licence: Licence) : Availability
    data class InService(val reason: String) : Availability
    data class Booked(val number: Int, val due: LocalDate) : Availability
}

class HireDesk(
    private val inventory: Inventory,
    private val maintenance: MaintenancePlan,
    private val tariff: Tariff = Tariff.Daily
) : Lookup<Int, Hire> {
    constructor(inventory: Inventory) : this(inventory, MaintenancePlan())

    private val hires = linkedMapOf<Int, Hire>()
    private val holds = mutableMapOf<AssetTag, Condition.Damaged>()
    private val changes = mutableListOf<Hire>()

    val ledger = Ledger()
    var nextNumber: Int = 1
        private set

    override fun get(key: Int): Hire? = hires[key]

    fun availability(member: Member, tag: AssetTag, period: Period): Availability =
        availability(member, requireNotNull(inventory[tag]) { "Unknown asset $tag" }, period, except = null)

    private fun availability(
        member: Member,
        item: Equipment,
        period: Period,
        except: Int?
    ): Availability {
        if (!(member canHire item)) return Availability.LicenceRequired(item.licence)
        holds[item.tag]?.let { return Availability.InService(it.note) }
        maintenance.firstConflict(item, period)?.let { return Availability.InService(it.reason) }

        val other = hires.values.firstOrNull {
            it.active && it.number != except && it.item.tag == item.tag && (it.period overlaps period)
        }
        return if (other == null) Availability.Available else Availability.Booked(other.number, other.period.due)
    }

    fun reserve(member: Member, tag: AssetTag, period: Period): Hire {
        val item = requireNotNull(inventory[tag]) { "Unknown asset $tag" }
        checkAvailable(member, item, period)
        val quote = tariff.charge(item, period)
        return save(Hire(nextNumber++, item, member, period, quote))
    }

    fun extend(number: Int, days: Long): Hire {
        val hire = lookupHire(number)
        check(hire.active) { "Cannot extend closed hire $number" }
        val revised = hire.period.extend(days)
        checkAvailable(hire.member, hire.item, revised, except = number)
        return save(hire.copy(period = revised, fee = tariff.charge(hire.item, revised)))
    }

    fun collect(number: Int, date: LocalDate, clerk: String): Hire {
        val hire = lookupHire(number)
        check(hire.stage == Stage.Reserved && date in hire.period)
        require(clerk.isNotBlank())
        checkAvailable(hire.member, hire.item, hire.period, except = number)
        check(hires.values.none { it.item.tag == hire.item.tag && it.stage is Stage.Out }) {
            "Awaiting return of ${hire.item.tag}"
        }
        return save(hire.copy(stage = Stage.Out(date, clerk)))
    }

    fun receive(number: Int, date: LocalDate, condition: Condition = Condition.Clear): Hire {
        val hire = lookupHire(number)
        val out = hire.stage as? Stage.Out ?: error("Hire $number is not checked out")
        require(!date.isBefore(out.collected))
        val fee = lateFee(hire, date)
        if (condition is Condition.Damaged) holds[hire.item.tag] = condition
        return save(hire.copy(stage = Stage.Returned(date, condition, fee)))
    }

    fun release(tag: AssetTag): Condition.Damaged =
        holds.remove(tag) ?: error("No damage hold on $tag")

    fun cancel(number: Int, reason: String): Hire {
        val hire = lookupHire(number)
        check(hire.stage == Stage.Reserved)
        require(reason.isNotBlank())
        return save(hire.copy(stage = Stage.Cancelled(reason)))
    }

    private fun lateFee(hire: Hire, date: LocalDate): Money {
        val overdue = ChronoUnit.DAYS.between(hire.period.due, date).coerceAtLeast(0L)
        return hire.item.dailyRate * overdue
    }

    private fun lookupHire(number: Int) = requireNotNull(hires[number]) { "Unknown hire $number" }

    private fun checkAvailable(member: Member, item: Equipment, period: Period, except: Int? = null) {
        when (val result = availability(member, item, period, except)) {
            Availability.Available -> Unit
            is Availability.Booked -> error("Hire ${result.number} runs until ${result.due}")
            is Availability.InService -> error(result.reason)
            is Availability.LicenceRequired -> error("Requires ${result.licence.label}")
        }
    }

    private fun save(hire: Hire): Hire {
        hires[hire.number] = hire
        changes += hire
        return hire
    }

    inner class Ledger internal constructor() {
        fun history(number: Int): List<Hire> = changes.filter { it.number == number }
        fun active(): List<Hire> = hires.values.filter(Hire::active)
        fun overdue(today: LocalDate): List<Hire> = active()
            .filter { it.stage is Stage.Out && it.period.due < today }
            .sortedWith(compareBy({ it.period.due }, { it.item.tag }))
    }
}
