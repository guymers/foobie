// Copyright (c) 2013-2020 Rob Norris and Contributors
// This software is licensed under the MIT License (MIT).
// For more information see LICENSE or https://opensource.org/licenses/MIT

package doobie.postgres.instances

import cats.Show
import org.postgresql.util.PGobject

given showPGobject: Show[PGobject] = Show.show(o => Option(o.getValue).fold("null")(_.take(250)))
