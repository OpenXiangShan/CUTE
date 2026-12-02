
package cute

import org.chipsalliance.cde.config._

/** The request width is local to this storer. Every physical ACK lane remains connected. */
class MultiChannelTrStorer(requestChannelCount: Int, contextName: String)(implicit p: Parameters)
    extends TrLineStorer(requestChannelCount, legacy = false) {
    override def desiredName: String = s"MultiChannelTrStorer_${VerilogNameHelper.sanitize(contextName)}"
}
