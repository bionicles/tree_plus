data class Store<T>(val key: String, private val hidden: T) {
    companion object {
        const val LIMIT = 2
    }
    suspend fun load(): T = hidden
}
internal fun hidden() {}
fun String.trimKey(): String = trim()
typealias Key = String
