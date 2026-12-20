@file:JvmName("HireDocuments")

package hire

import java.time.LocalDate
import java.time.format.DateTimeFormatter
import java.time.format.FormatStyle
import java.util.Locale

@Target(AnnotationTarget.CLASS)
@Retention(AnnotationRetention.RUNTIME)
annotation class Document(val title: String, val version: Int = 1)

abstract class Form<in T>(protected val locale: Locale) {
    private val template by lazy { javaClass.getAnnotation(Document::class.java) }
    private val dates by lazy {
        DateTimeFormatter.ofLocalizedDate(FormatStyle.SHORT)
            .withLocale(locale)
    }

    protected fun date(day: LocalDate): String = dates.format(day)
    protected open fun title(): String = template?.title ?: "Workshop"
    protected abstract fun lines(value: T): Sequence<String>

    operator fun invoke(value: T): String = buildString {
        appendLine(title())
        for (line in lines(value)) appendLine(line)
    }.trimEnd()
}

@Document("Equipment hire", version = 3)
class Receipt(locale: Locale = Locale.UK) : Form<Hire>(locale) {
    override fun lines(value: Hire) = sequence {
        val (number, item, member, period) = value
        yield("#$number · ${item.name} [${item.tag}]")
        yield("${member.name} · ${date(period.start)} → ${date(period.due)}")

        when (val stage = value.stage) {
            is Stage.Cancelled -> yield("Cancelled · ${stage.reason}")
            Stage.Reserved -> {
                yield("Estimated charge ${value.fee.format(locale)}")
                yield("Deposit on collection ${item.deposit.format(locale)}")
            }
            is Stage.Out -> {
                yield("Collected from ${stage.clerk} on ${date(stage.collected)}")
                yield("Before returning the equipment")
                yieldAll(item.returnChecklist.map { "  □ $it" })
            }
            is Stage.Returned -> {
                yield("Received on ${date(stage.date)}")
                if (stage.lateFee > Money.ZERO) yield("Overdue charge ${stage.lateFee.format(locale)}")
                yield("Total ${value.total.format(locale)}")
                if (stage.condition is Condition.Damaged) yield("Inspection required · ${stage.condition.note}")
            }
        }
    }
}

@Document("Overdue equipment")
class Reminder(private val today: LocalDate, locale: Locale = Locale.UK) : Form<List<Hire>>(locale) {
    override fun title() = "${super.title()} · ${date(today)}"

    override fun lines(value: List<Hire>) = sequence {
        for ((number, hires) in value.groupBy { it.member.number }) {
            yield("$number · ${hires.first().member.name}")
            for (hire in hires.sortedBy { it.period.due }) {
                yield("  ${hire.item.tag} · due ${date(hire.period.due)}")
            }
        }
    }
}

fun interface PrintQueue {
    suspend fun send(text: String)
}

suspend fun <T> Form<T>.printBatch(items: Iterable<T>, queue: PrintQueue) {
    for (item in items) queue.send(this(item))
}
