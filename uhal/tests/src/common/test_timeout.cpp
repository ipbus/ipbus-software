/*
---------------------------------------------------------------------------

    This file is part of uHAL.

    uHAL is a hardware access library and programming framework
    originally developed for upgrades of the Level-1 trigger of the CMS
    experiment at CERN.

    uHAL is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    uHAL is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with uHAL.  If not, see <http://www.gnu.org/licenses/>.

      Marc Magrans de Abril, CERN
      email: marc.magrans.de.abril <AT> cern.ch

      Andrew Rose, Imperial College, London
      email: awr01 <AT> imperial.ac.uk

      Tom Williams, Rutherford Appleton Laboratory, Oxfordshire
      email: tom.williams <AT> cern.ch

---------------------------------------------------------------------------
*/

#include "uhal/uhal.hpp"


#include <chrono>
#include <cstdlib>
#include <iostream>
#include <thread>
#include <typeinfo>

#include <boost/test/unit_test.hpp>

#include "uhal/ProtocolUDP.hpp"
#include "uhal/ProtocolTCP.hpp"
#include "uhal/ProtocolPCIe.hpp"
#include "uhal/ProtocolControlHub.hpp"

#include "uhal/tests/definitions.hpp"
#include "uhal/tests/fixtures.hpp"
#include "uhal/tests/tools.hpp"


namespace uhal {
namespace tests {


UHAL_TESTS_DEFINE_CLIENT_TEST_CASES(TimeoutTestSuite, check_timeout, DummyHardwareFixture,
{
  hwRunner.setReplyDelay( std::chrono::milliseconds(timeout) + std::chrono::seconds(1) );
  HwInterface hw = getHwInterface();

  // Check we get an exception when first packet timeout occurs (dummy hardware only has delay on first packet)
  BOOST_CHECK_THROW ( { hw.getNode ( "REG" ).read();  hw.dispatch(); } , uhal::exception::ClientTimeout );

  const std::chrono::milliseconds sleepDuration = std::chrono::milliseconds(timeout) + std::chrono::seconds(1);
  BOOST_TEST_MESSAGE("Sleeping for " << sleepDuration.count() << "ms to allow DummyHardware to clear itself");
  std::this_thread::sleep_for(sleepDuration);
  // Check we can continue as normal without further exceptions.
  uint32_t x = static_cast<uint32_t> ( rand() );
  ValWord<uint32_t> y;
  BOOST_CHECK_NO_THROW (
    hw.getNode ( "REG" ).write ( x );
    y = hw.getNode ( "REG" ).read();
    hw.dispatch();
  );
  BOOST_CHECK ( x == y );
}
)


// setTimeoutPeriod(0) disables the timeout: a reply that arrives later than the default timeout must still be
// received, without any timeout exception. Direct UDP and TCP clients only, since the ControlHub applies its own
// timeout towards the target, and the PCIe client has its own timeout handling.
template <DeviceType type>
void checkTimeoutDisabled(DummyHardwareFixture<type>& aFixture)
{
  aFixture.hwRunner.setReplyDelay( std::chrono::milliseconds(AbstractFixture::timeout) + std::chrono::seconds(1) );
  HwInterface hw = aFixture.getHwInterface();
  hw.setTimeoutPeriod(0);

  uint32_t x = static_cast<uint32_t> ( rand() );
  ValWord<uint32_t> y;
  BOOST_CHECK_NO_THROW (
    hw.getNode ( "REG" ).write ( x );
    y = hw.getNode ( "REG" ).read();
    hw.dispatch();
  );
  BOOST_CHECK ( y.valid() );
  BOOST_CHECK ( x == y );
}

#define UHAL_TESTS_DEFINE_TIMEOUT_DISABLED_TEST_CASE( suite_name, device_type ) \
  BOOST_AUTO_TEST_SUITE( suite_name ) \
  BOOST_AUTO_TEST_SUITE( TimeoutTestSuite ) \
  BOOST_FIXTURE_TEST_CASE( check_timeout_disabled , DummyHardwareFixture<device_type> ) \
  { \
    checkTimeoutDisabled(*this); \
  } \
  BOOST_AUTO_TEST_SUITE_END() \
  BOOST_AUTO_TEST_SUITE_END()

UHAL_TESTS_DEFINE_TIMEOUT_DISABLED_TEST_CASE( ipbusudp_1_3, IPBUS_1_3_UDP )
UHAL_TESTS_DEFINE_TIMEOUT_DISABLED_TEST_CASE( ipbustcp_1_3, IPBUS_1_3_TCP )
UHAL_TESTS_DEFINE_TIMEOUT_DISABLED_TEST_CASE( ipbusudp_2_0, IPBUS_2_0_UDP )
UHAL_TESTS_DEFINE_TIMEOUT_DISABLED_TEST_CASE( ipbustcp_2_0, IPBUS_2_0_TCP )


} // end ns tests
} // end ns uhal
