package hire

import java.math.BigDecimal
import java.text.NumberFormat
import java.time.LocalDate
import java.time.temporal.ChronoUnit
import java.util.Currency
import java.util.Locale

@JvmInline
value class AssetTag private constructor(val value: String) : Comparable<AssetTag> {
    override fun compareTo(other: AssetTag): Int = value.compareTo(other.value)
    override fun toString(): String = value

    companion object {
        private val format = Regex("[A-Z]{2,4}-[0-9]{3,}")

        fun parse(input: String): AssetTag {
            val normalized = input.trim().uppercase(Locale.ROOT)
            require(format.matches(normalized)) { "Invalid asset tag $input" }
            return AssetTag(normalized)
        }
    }
}

@JvmInline
value class Money(val cents: Long) : Comparable<Money> {
    init {
        require(cents >= 0) { "Negative charge" }
    }

    operator fun plus(other: Money) = Money(Math.addExact(cents, other.cents))
    operator fun times(days: Long) = Money(Math.multiplyExact(cents, days))
    override fun compareTo(other: Money) = cents.compareTo(other.cents)

    fun format(locale: Locale = Locale.UK): String {
        val amount = NumberFormat.getCurrencyInstance(locale)
        amount.currency = Currency.getInstance("GBP")
        return amount.format(BigDecimal.valueOf(cents, 2))
    }

    companion object {
        val ZERO = Money(0)
    }
}

/** Collection includes the first day. Another booking can start on the return date. */
data class Period(val start: LocalDate, val due: LocalDate) {
    init {
        require(due > start) { "Hire must cover at least one day" }
    }

    val days: Long get() = ChronoUnit.DAYS.between(start, due)
    operator fun contains(date: LocalDate): Boolean =
        date >= start && date < due
    infix fun overlaps(other: Period): Boolean =
        start < other.due && other.start < due

    fun extend(days: Long): Period {
        require(days > 0)
        return copy(due = due.plusDays(days))
    }
}

enum class Licence(val label: String) {
    GENERAL("Open workshop"),
    POWER("Power tools"),
    HEIGHT("Work at height")
}

sealed interface Equipment {
    val tag: AssetTag
    val name: String
    val dailyRate: Money
    val licence: Licence
    val deposit: Money get() = dailyRate * 2
}

data class Drill(
    override val tag: AssetTag,
    val volts: Int,
    override val dailyRate: Money = Money(1_200)
) : Equipment {
    init {
        require(volts > 0)
    }

    override val name = "$volts V cordless drill"
    override val licence = Licence.POWER
}

data class Ladder(
    override val tag: AssetTag,
    val sections: Int,
    override val dailyRate: Money = Money(850)
) : Equipment {
    init {
        require(sections > 0)
    }

    override val name = "$sections-section ladder"
    override val licence = Licence.HEIGHT
    override val deposit: Money get() = dailyRate * 3
}

data class Toolkit(
    override val tag: AssetTag,
    override val name: String,
    override val dailyRate: Money = Money(450)
) : Equipment {
    override val licence = Licence.GENERAL
}

val Equipment.returnChecklist: List<String>
    get() = when (this) {
        is Drill -> listOf("Charger", "$volts V battery", "Chuck key")
        is Ladder -> List(sections) { index -> "Section ${index + 1} latch" }
        is Toolkit -> listOf("Inventory card", "Case fasteners")
    }

data class Member(
    val number: String,
    val name: String,
    val licences: Set<Licence> = emptySet()
) {
    init {
        require(number.isNotBlank() && name.isNotBlank())
    }

    infix fun canHire(item: Equipment): Boolean =
        item.licence == Licence.GENERAL || item.licence in licences
}
